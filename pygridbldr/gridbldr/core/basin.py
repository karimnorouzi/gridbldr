"""Sub-basin delineation from the nprop surface (GRID BUILDER ``basin.f90``).

Ports the basin menu's four procedures:

- :func:`find_sub_basins`        find local minima (basin "seed" nodes)
- :func:`nodes_to_basins`        trace every node down the steepest
                                 descent to a seed basin
- :func:`search_basin_exit_elev` iterative drain analysis: each basin
                                 gets an exit elevation + drain target
- :func:`nprop_from_basin_exit_elev` raise nprop to the basin exit
                                 elevation (ponding)

The Fortran algorithm operates on the node connection graph
(``node_connections``).  See ``basin.f90`` for the original; the port is
deliberately line-for-line so behaviour matches for irregular meshes.
"""
from __future__ import annotations

import math
from typing import Dict, List, Optional, Sequence, Tuple

from .grid import Grid
from .connections import node_connections, node_connections_from_quads
from . import iofmt


# ======================================================================
# sub-basin seeds
# ======================================================================
def find_sub_basins(grid: Grid) -> List[int]:
    """Return the node numbers of every local minimum of nprop.

    A node is a basin *seed* when no connected node has a strictly
    smaller nprop value.  Mirrors ``find_sub_basins`` (basin.f90): pure
    minima (compared against neighbours) become new basins.
    """
    if not grid.nprop or len(grid.nprop) != grid.nn:
        raise ValueError("find_sub_basins requires a nodal nprop surface")
    conn = node_connections(grid)
    seeds: List[int] = []
    for i in range(1, grid.nn + 1):
        hi = True
        for j in conn[i - 1]:
            if grid.nprop[j - 1] < grid.nprop[i - 1]:
                hi = False
                break
        if hi:
            seeds.append(i)
    return seeds


# ======================================================================
# trace to basins
# ======================================================================
def nodes_to_basins(grid: Grid, seeds: Sequence[int],
                    chosen: Optional[Sequence[int]] = None) -> List[int]:
    """Assign every node a basin number (0 = unassigned / chosen outlet).

    Port of ``nodes_to_basins`` + ``find_sub_basins`` combined: ``seeds``
    are the local minima found by :func:`find_sub_basins`; each seed
    becomes basin 1..nbasin.  Chosen nodes (``chosen``, 1-based) remain
    basin 0 (system outlet).  Returns a 1-based list ``basin_num``.

    Each un-chosen node traces the steepest downhill path (minimum
    nprop difference, ties broken by connection order) until it reaches
    a seed or an already-assigned node.
    """
    if not grid.nprop or len(grid.nprop) != grid.nn:
        raise ValueError("nodes_to_basins requires a nodal nprop surface")
    conn = node_connections(grid)
    chosen_set = set(chosen or [])
    basin_num: List[int] = [0] * grid.nn
    nbasin = 0
    for seed in seeds:
        if not (1 <= seed <= grid.nn):
            continue
        if seed in chosen_set:
            basin_num[seed - 1] = 0
            continue
        nbasin += 1
        basin_num[seed - 1] = nbasin

    # trace each un-assigned, un-chosen node
    for i in range(1, grid.nn + 1):
        if i in chosen_set:
            continue
        if basin_num[i - 1] != 0:
            continue
        # follow steepest descent
        nd_cur = i
        seen = set()
        found = False
        while not found:
            if nd_cur in seen:              # safety (cycle)
                break
            seen.add(nd_cur)
            slope_max = 0.0
            nmax = 0
            for j in conn[nd_cur - 1]:
                dist = math.hypot(grid.x[nd_cur - 1] - grid.x[j - 1],
                                  grid.y[nd_cur - 1] - grid.y[j - 1])
                dslope = grid.nprop[j - 1] - grid.nprop[nd_cur - 1]
                if dslope < slope_max:
                    slope_max = dslope
                    nmax = j
            if nmax != 0:
                nd_cur = nmax
            if basin_num[nd_cur - 1] == 0:
                # check whether nd_cur is a seed of a basin
                if nd_cur in seeds:
                    for k in range(1, nbasin + 1):
                        pass                      # (seeds tracked below)
            else:
                basin_num[i - 1] = basin_num[nd_cur - 1]
                found = True

    # second pass: any node stuck with basin 0 that eventually reaches a
    # non-zero basin gets assigned (covers the "found via seed" case)
    changed = True
    while changed:
        changed = False
        for i in range(1, grid.nn + 1):
            if i in chosen_set or basin_num[i - 1] != 0:
                continue
            for j in conn[i - 1]:
                if j in chosen_set:
                    continue
                if basin_num[j - 1] != 0:
                    basin_num[i - 1] = basin_num[j - 1]
                    changed = True
                    break
    return basin_num


# ======================================================================
# basin exit elevations
# ======================================================================
def search_basin_exit_elev(grid: Grid, basin_num: Sequence[int],
                           seeds: Sequence[int],
                           chosen: Optional[Sequence[int]] = None
                           ) -> Dict[int, Tuple[float, int, int]]:
    """Iteratively compute each basin's exit elevation.

    Port of ``search_basin_exit_elev`` (basin.f90).  Returns a dict
    ``basin -> (exit_elev, drains_to, drain_node)``:

    - ``exit_elev``  the lowest spill elevation from the basin
    - ``drains_to``  the neighbouring basin it spills into (0 = none)
    - ``drain_node`` the node at the spill

    Basins drain to each other; basins that mutually drain are *merged*
    and renumbered until no mutual drains remain (the source routine
    condenses basin numbers during iteration).
    """
    if not grid.nprop or len(grid.nprop) != grid.nn:
        raise ValueError("requires nprop surface")
    nbasin = max(basin_num) if basin_num else 0
    chosen_set = set(chosen or [])
    bn = list(basin_num)
    seeds = list(seeds)

    exit_elev = {k: float("inf") for k in range(1, nbasin + 1)}
    drains_to = {k: 0 for k in range(1, nbasin + 1)}
    drain_node = {k: 0 for k in range(1, nbasin + 1)}
    conn = node_connections(grid)

    merging = True
    ipass = 0
    while merging:
        ipass += 1
        if ipass > 1000:                # safety against non-convergence
            break
        for k in range(1, nbasin + 1):
            exit_elev[k] = float("inf")
            drains_to[k] = 0
            drain_node[k] = 0
        # outlet basins (chosen seed coincides with outlet)
        for i in range(1, nbasin + 1):
            if i - 1 < len(seeds) and seeds[i - 1] in chosen_set:
                exit_elev[i] = grid.nprop[seeds[i - 1] - 1]
                drain_node[i] = seeds[i - 1]
        # find connections across basin divides
        for i in range(1, grid.nn + 1):
            for j in conn[i - 1]:
                if j <= i:
                    continue
                ib1 = bn[i - 1]
                ib2 = bn[j - 1]
                if ib1 == 0 or ib2 == 0 or ib1 == ib2:
                    continue
                if grid.nprop[i - 1] >= grid.nprop[j - 1]:
                    de = grid.nprop[i - 1]
                    dn = i
                else:
                    de = grid.nprop[j - 1]
                    dn = j
                if de < exit_elev[ib1]:
                    exit_elev[ib1] = de
                    drains_to[ib1] = ib2
                    drain_node[ib1] = dn
                if de < exit_elev[ib2]:
                    exit_elev[ib2] = de
                    drains_to[ib2] = ib1
                    drain_node[ib2] = dn
        # merge basins that mutually drain
        lc = [0] * (nbasin + 1)
        merging = False
        for i in range(1, nbasin + 1):
            for j in range(i + 1, nbasin + 1):
                if drains_to[i] == j and drains_to[j] == i:
                    merging = True
                    for k in range(j, nbasin + 1):
                        lc[k] += 1
                    # renumber basin j -> i
                    for k in range(1, grid.nn + 1):
                        if bn[k - 1] == j:
                            bn[k - 1] = i
                    break
            if merging:
                break
        nbasin -= lc[nbasin]
        new_bn = []
        for k in range(1, grid.nn + 1):
            b = bn[k - 1]
            if b > 0 and b - lc[b] < 1:
                b = 1
            new_bn.append(b - lc[b] if b > 0 else 0)
        bn = new_bn
        new_exit: Dict[int, float] = {}
        new_drains: Dict[int, int] = {}
        new_dnode: Dict[int, int] = {}
        for k in range(1, nbasin + 1):
            orig = k + lc[k] if k + lc[k] <= len(exit_elev) else k
            new_exit[k] = exit_elev.get(orig, float("inf"))
            nd = drains_to.get(orig, 0)
            new_drains[k] = max(0, nd - lc[nd]) if 0 < nd <= len(lc) else 0
            new_dnode[k] = drain_node.get(orig, 0)
        # remap seeds for the next pass
        seeds = [s for s in seeds if s and 0 < bn[s - 1] <= nbasin]
        exit_elev, drains_to, drain_node = new_exit, new_drains, new_dnode
    return {k: (exit_elev.get(k, float("inf")),
                drains_to.get(k, 0),
                drain_node.get(k, 0))
            for k in range(1, nbasin + 1)}


def nprop_from_basin_exit_elev(grid: Grid, basin_num: Sequence[int],
                               exit_elev: Dict[int, float]) -> None:
    """Raise nprop at every node to at least its basin's exit elevation.

    Mirrors ``nprop_from_basin_exit_elev`` (basin.f90) - used to impose
    ponding: nodes in a closed depression keep the water level at the
    spill elevation.
    """
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    for i in range(1, grid.nn + 1):
        b = basin_num[i - 1]
        if b in exit_elev:
            grid.nprop[i - 1] = max(grid.nprop[i - 1], exit_elev[b])


# ======================================================================
# convenience
# ======================================================================
def delineate_basins(grid: Grid, chosen: Optional[Sequence[int]] = None,
                     ) -> Tuple[List[int], List[int], Dict[int, Tuple]]:
    """One-call basin delineation.

    Returns ``(seeds, basin_num, exits)`` where ``seeds`` are the local
    minima, ``basin_num`` the per-node basin number and ``exits`` the
    ``{basin: (exit_elev, drains_to, drain_node)}`` dict.
    """
    seeds = find_sub_basins(grid)
    basin_num = nodes_to_basins(grid, seeds, chosen)
    exits = search_basin_exit_elev(grid, basin_num, seeds, chosen)
    return seeds, basin_num, exits


def basin_summary(grid: Grid, basin_num: Sequence[int]) -> Dict[int, dict]:
    """Per-basin statistics dict: node count, min/max/mean nprop."""
    stats: Dict[int, dict] = {}
    for i in range(1, grid.nn + 1):
        b = basin_num[i - 1]
        if b <= 0:
            continue
        s = stats.setdefault(b, {"nn": 0, "min": float("inf"),
                                 "max": float("-inf"), "sum": 0.0})
        s["nn"] += 1
        v = grid.nprop[i - 1] if i <= len(grid.nprop) else 0.0
        s["min"] = min(s["min"], v)
        s["max"] = max(s["max"], v)
        s["sum"] += v
    for b, s in stats.items():
        s["mean"] = s["sum"] / s["nn"] if s["nn"] else 0.0
    return stats


# ======================================================================
# remove plateaus  (basin.f90 remove_plateaus)
# ======================================================================
def remove_plateaus(grid: Grid,
                    chosen: Optional[Sequence[int]] = None,
                    nprop_fac: float = 1.0e-3,
                    quad_mesh: bool = False) -> int:
    """Remove nprop *plateaus* by nudging every node that shares its
    nprop value with a neighbour.

    Mirrors ``remove_plateaus`` (basin.f90).  The original is used to
    make drainage work on flat DEM surfaces: nodes whose nprop equals a
    neighbour's (i.e. horizontal plateaus) are flagged for adjustment -
    except **chosen** nodes (system outlets).  Each flagged node then
    gets

    ``nprop(i) -= dc / size_normal * nprop_fac``

    where ``dc`` is the distance from the grid centroid and
    ``size_normal = sqrt((xmax-xmin)*(ymax-ymin))/2``.  The net effect
    is a tiny inward slope towards the centre so no flat spots remain.

    Parameters
    ----------
    grid : Grid
        The grid whose ``nprop`` array is modified in place.
    chosen : sequence of int, optional
        1-based node numbers that must *not* be adjusted (outlets).
    nprop_fac : float
        The elevation adjustment factor (1e-3 = 1 mm if elevations in
        metres).  Exposed for testing / tuning.
    quad_mesh : bool
        When True the node connections are built with
        :func:`node_connections_from_quads` (rect_mesh in the Fortran).

    Returns
    -------
    int
        Number of nodes adjusted.
    """
    if not grid.nprop or len(grid.nprop) != grid.nn:
        raise ValueError("remove_plateaus requires a nodal nprop surface")
    if quad_mesh:
        conn = node_connections_from_quads(grid)
    else:
        conn = node_connections(grid)

    chosen_set = set(int(c) for c in (chosen or []))
    adjust = [False] * grid.nn
    min_x = min_y = 1.0e20
    max_x = max_y = -1.0e20
    sum_x = sum_y = 0.0
    for i in range(grid.nn):
        x, y = grid.x[i], grid.y[i]
        sum_x += x
        sum_y += y
        min_x = min(min_x, x)
        max_x = max(max_x, x)
        min_y = min(min_y, y)
        max_y = max(max_y, y)
        v = grid.nprop[i]
        for j in conn[i]:
            if grid.nprop[j - 1] == v:
                if (i + 1) not in chosen_set:
                    adjust[i] = True
                break

    size_normal = math.sqrt((max_x - min_x) * (max_y - min_y)) / 2.0
    if size_normal <= 0.0:
        return 0
    xc = sum_x / grid.nn
    yc = sum_y / grid.nn
    n_adj = 0
    for i in range(grid.nn):
        if not adjust[i]:
            continue
        dc = math.hypot(xc - grid.x[i], yc - grid.y[i])
        grid.nprop[i] -= dc / size_normal * nprop_fac
        n_adj += 1
    return n_adj
