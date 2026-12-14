"""Well definition and refinement (GRID BUILDER ``well.f90``).

Wells are defined in ``.wel`` coordinate files::

    well_esize          (target element size at each well)
    x y                 (one well on each line)
    ...

``well_esize`` is the desired maximum ``node_spacing`` around each well;
wells whose nearest node is already flagged ``well`` (bit 12) are
rejected and written to ``<file>.rejects``.

The well menu flow is:

1. :func:`read_wells`   -- read the coordinates, locate the nearest node
2. :func:`make_wells`   -- move each node to the well location, flag it,
                           ``relax_grid``
3. :func:`refine_wells` -- locally refine until the node spacing around
                           every well satisfies ``node_spacing <=
                           well_esize``
"""
from __future__ import annotations

import math
import os
from typing import List, Optional, Sequence, Tuple

from .grid import Grid
from .connections import node_connections
from .checks import relax_grid
from .editing import refine_elements
from .iofmt import WELL


def find_node(grid: Grid, x: float, y: float,
              xy_ratio: float = 1.0) -> int:
    """Return the node closest to (x, y) (1-based number).

    Same as the Fortran ``find_node`` (nd.f90): minimises the Euclidean
    distance, optionally stretched in y by ``xy_ratio`` for
    cross-section views.
    """
    best = 1
    best_d = float("inf")
    for i in range(grid.nn):
        f1 = math.hypot(x - grid.x[i], (y - grid.y[i]) * xy_ratio)
        if f1 < best_d:
            best_d = f1
            best = i + 1
    return best


# ======================================================================
# reading
# ======================================================================
def read_wells(grid: Grid, path: str, rejects_path: Optional[str] = None
               ) -> Tuple[float, List[Tuple[float, float, int]]]:
    """Read a ``.wel`` file and return ``(well_esize, wells)``.

    ``wells`` is a list of ``(x, y, node)`` tuples for every well that
    could be placed.  A well whose nearest node is already flagged with
    bit ``well`` (i.e. already used by an earlier well in the same file
    or by a previous run) is *rejected*: it is not returned and, if any
    rejections occur, a ``<path>.rejects`` file is written with one
    ``x y node`` line per rejected well after a header line.

    Mirrors ``read_wells`` in well.f90 (the Fortran also refuses wells
    on boundary nodes; we keep the same behaviour).
    """
    well_esize = 0.0
    wells: List[Tuple[float, float, int]] = []
    rejects: List[Tuple[float, float, int]] = []
    with open(path) as f:
        well_esize = float(f.readline().split()[0])
        for line in f:
            toks = line.split()
            if len(toks) < 2:
                continue
            try:
                x, y = float(toks[0]), float(toks[1])
            except ValueError:
                continue
            node = find_node(grid, x, y)
            if node > len(grid.node_flag) or \
                    not (grid.node_flag[node - 1] & (1 << WELL)):
                wells.append((x, y, node))
            else:
                rejects.append((x, y, node))

    if rejects:
        rpath = rejects_path or (path + ".rejects")
        with open(rpath, "w") as f:
            f.write("Well#     X       Y        node\n")
            for k, (xw, yw, nde) in enumerate(rejects, start=1):
                f.write(f"{k} {xw:.15g} {yw:.15g} {nde}\n")
    return well_esize, wells


# ======================================================================
# placement
# ======================================================================
def make_wells(grid: Grid, wells: Sequence[Tuple[float, float, int]],
               relax: bool = True) -> int:
    """Move each well node on to its well coordinate and flag it (bit
    ``well``); optionally smooth the grid afterwards.

    Returns the number of wells placed.  Mirrors ``make_wells`` in
    well.f90: the node is moved to the well location and flagged, then
    ``relax_grid`` moves every non-boundary / non-well node to the mean
    of its neighbours.
    """
    for xw, yw, jw in wells:
        if not (1 <= jw <= grid.nn):
            continue
        grid.x[jw - 1] = xw
        grid.y[jw - 1] = yw
        grid.node_flag[jw - 1] |= (1 << WELL)
    if relax and wells:
        relax_grid(grid)
    return len(wells)


# ======================================================================
# refinement
# ======================================================================
def node_spacing(grid: Grid, node: int) -> float:
    """Mean distance from ``node`` to the nodes it is connected to.

    Port of ``node_spacing`` (well.f90) - used to decide whether the
    mesh around a well is fine enough.
    """
    conn = node_connections(grid)
    nb = conn[node - 1] if 1 <= node <= len(conn) else []
    if not nb:
        return 0.0
    return sum(math.hypot(grid.x[node - 1] - grid.x[n - 1],
                          grid.y[node - 1] - grid.y[n - 1])
               for n in nb) / len(nb)


def choose_e_connected(grid: Grid, node: int) -> List[int]:
    """Return every element that contains ``node`` (1-based numbers)."""
    return [i for i, (a, b, c) in enumerate(grid.in_, start=1)
            if node in (a, b, c)]


def refine_wells(grid: Grid, wells: Sequence[Tuple[float, float, int]],
                 well_esize: float, progress=None) -> int:
    """Refine the mesh around wells until ``node_spacing(jw) <=
    well_esize`` for every well.

    Port of ``refine_wells`` (well.f90): all neighbours of each well
    node are flagged ``well`` (so they will not be moved by the
    subsequent relaxation), then a fixed-point iteration flags the
    elements connected to any under-resolved well and subdivides them
    while any well remains under-resolved.

    Returns the number of refinement rounds performed.
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    conn = node_connections(grid)
    well_set = set()
    for _, _, jw in wells:
        if 1 <= jw <= grid.nn:
            grid.node_flag[jw - 1] |= (1 << WELL)
            well_set.add(jw)
            for n in conn[jw - 1]:
                grid.node_flag[n - 1] |= (1 << WELL)

    nn_old = grid.nn
    rounds = 0
    while True:
        stop = True
        chosen: List[int] = []
        for _, _, jw in wells:
            if not (1 <= jw <= grid.nn):
                continue
            if node_spacing(grid, jw) > well_esize:
                chosen.extend(choose_e_connected(grid, jw))
                stop = False
        if stop:
            break
        chosen = sorted(set(chosen))
        refine_elements(grid, chosen, progress)
        rounds += 1

    # flag every node created by the refinement so later relaxation
    # leaves the refined region alone
    for i in range(nn_old + 1, grid.nn + 1):
        grid.node_flag[i - 1] |= (1 << WELL)
    progress(100, f"Refined wells: {rounds} rounds -> "
                  f"{grid.nn - nn_old} new nodes")
    return rounds
