"""Hydrograph definitions (GRID BUILDER ``hydrograph.f90``).

A *hydrograph* is a chain of mesh nodes (the channel/bank line) together
with, for every node in the chain, the set of *contributing* neighbours:
nodes that lie on the same side of the chain as the inside of the
channel bend.  The list is used to define the catchment that discharges
to that stretch of the channel.

Ports:

- :func:`add_hydrograph`     rebuild a chain + contributing nodes from a
                             node list (``add_hydrograph``)
- :func:`save_hydrograph`    write ``<prefix>.hydrograph.<name>``
- :func:`read_hydrograph`    read a hydrograph file back

File layout (list-directed, so tokens may wrap across lines)::

    <hydrograph name>
    <nnhyd>
    per hydrograph:
      <label>
      <nnlist_hyd>
      per node j:
        <hydlist(j)> <nicon_hyd(j)>
        per contributing node k:
          <icon_hyd(j,k)>

All node numbers are 1-based.
"""
from __future__ import annotations

import math
from typing import Dict, List, Optional, Sequence, Tuple

from .grid import Grid
from .connections import node_connections
from .geometry import int_angle


class Hydrograph:
    """A named hydrograph: a chain of nodes + their contributing nodes.

    Attributes
    ----------
    name : str
        The hydrograph name (file prefix / label).
    nodes : List[int]
        The chain nodes, ordered upstream -> downstream (1-based).
    contributing : List[List[int]]
        ``contributing[j]`` is the list of nodes contributing to
        ``nodes[j]`` (same length as ``nodes``).
    """

    def __init__(self, name: str = "", nodes: Optional[Sequence[int]] = None,
                 contributing: Optional[Sequence[Sequence[int]]] = None):
        self.name = name
        self.nodes = list(nodes or [])
        if contributing is None:
            contributing = [[] for _ in self.nodes]
        self.contributing = [list(c) for c in contributing]

    def __len__(self):
        return len(self.nodes)


def add_hydrograph(grid: Grid, nodes: Sequence[int],
                   name: str = "") -> Hydrograph:
    """Build a hydrograph from an ordered node list.

    For every node ``n1`` in the chain, walk the nodes connected to it
    (``node_connections``).  A connected node ``nc`` that is *not* part
    of the chain contributes to ``n1`` when the interior angle at the
    chain (computed with :func:`int_angle`) opens up on the side facing
    ``nc`` - i.e. ``phi - phi2 < 0`` where phi is the chain angle and
    phi2 the angle made by the upstream/current/downstream-of-nc path.

    Mirrors ``add_hydrograph`` in hydrograph.f90.  Returns the new
    :class:`Hydrograph`.
    """
    nodes = [int(n) for n in nodes]
    conn = node_connections(grid)
    hyd = Hydrograph(name, nodes)
    nset = set(nodes)
    for j, n1 in enumerate(nodes):
        # upstream / downstream anchor of the angle at node j
        if j == 0:                       # start: extend beyond first node
            x1 = grid.x[n1 - 1]
            y1 = grid.y[n1 - 1]
            if len(nodes) > 1:
                xds = grid.x[nodes[1] - 1]
                yds = grid.y[nodes[1] - 1]
            else:
                xds, yds = x1, y1
            re = -0.5
            xus = x1 * (1.0 - re) + xds * re
            yus = y1 * (1.0 - re) + yds * re
        elif j == len(nodes) - 1:        # end: extend beyond last node
            xus = grid.x[nodes[j - 1] - 1]
            yus = grid.y[nodes[j - 1] - 1]
            x1 = grid.x[n1 - 1]
            y1 = grid.y[n1 - 1]
            re = 1.5
            xds = xus * (1.0 - re) + x1 * re
            yds = yus * (1.0 - re) + y1 * re
        else:
            xus = grid.x[nodes[j - 1] - 1]
            yus = grid.y[nodes[j - 1] - 1]
            x1 = grid.x[n1 - 1]
            y1 = grid.y[n1 - 1]
            xds = grid.x[nodes[j + 1] - 1]
            yds = grid.y[nodes[j + 1] - 1]

        phi = int_angle(xus, yus, x1, y1, xds, yds)

        contrib: List[int] = []
        for nc in conn[n1 - 1]:
            if nc in nset:               # already on the chain - skip
                continue
            phi2 = int_angle(xus, yus, x1, y1, grid.x[nc - 1],
                             grid.y[nc - 1])
            if phi - phi2 < 0.0:
                contrib.append(nc)
        hyd.contributing[j] = contrib
    return hyd


def contributing_geometry(grid: Grid, hyd: Hydrograph) -> Dict[int, List[int]]:
    """Return ``{chain_node: [contributing node, ...]}`` for a
    :class:`Hydrograph` (in the same shape as the file layout)."""
    return {hyd.nodes[j]: list(hyd.contributing[j])
            for j in range(len(hyd.nodes))}


def save_hydrograph(grid: Grid, path: str, hydrographs: Sequence[Hydrograph],
                    ) -> str:
    """Write one or more hydrographs to ``path``.

    If ``path`` does not end in ``.hydrograph.<name>`` the file is named
    ``<path>.hydrograph.<name>`` using the first hydrograph's name, as
    the Fortran does.  Mirrors ``save_hydrograph``.
    """
    if not hydrographs:
        raise ValueError("no hydrographs to save")
    name = hydrographs[0].name or "hydrograph"
    if not path.endswith(".hydrograph."):
        path = f"{path}.hydrograph.{name}"
    with open(path, "w") as f:
        f.write(name + "\n")
        f.write(f" {len(hydrographs)}\n")
        for hyd in hydrographs:
            f.write((hyd.name or name) + "\n")
            f.write(f" {len(hyd.nodes)}\n")
            for n1, contrib in zip(hyd.nodes, hyd.contributing):
                f.write(f" {n1} {len(contrib)}\n")
                for c in contrib:
                    f.write(f" {c}\n")
    return path


def read_hydrograph(path: str) -> List[Hydrograph]:
    """Read a hydrograph file (``<prefix>.hydrograph.<name>``).

    Mirrors ``read_hydrograph``: the first line is the hydrograph name,
    then a list-directed count ``nnhyd``, then per-hydrograph label,
    node-count and per-node ``(node, ncontrib)`` + contributor lines.
    Returns a list of :class:`Hydrograph`.
    """
    with open(path) as f:
        name = f.readline().rstrip("\n")
        tok = []
        for line in f:
            tok.extend(line.split())

    def take(n):
        out = tok[:n]
        del tok[:n]
        return out

    nnhyd = int(take(1)[0])
    hydrographs: List[Hydrograph] = []
    for _ in range(nnhyd):
        label = take(1)[0]
        nnlist = int(take(1)[0])
        nodes = []
        contrib = []
        for _ in range(nnlist):
            n1 = int(take(1)[0])
            ncon = int(take(1)[0])
            nodes.append(n1)
            contrib.append([int(take(1)[0]) for _ in range(ncon)])
        # label is a token; the file may store multi-word labels - if a
        # label was quoted/packed, take(1) only got the first word.  Keep
        # it simple: labels are single tokens (as in the Fortran reader).
        hydrographs.append(Hydrograph(label, nodes, contrib))
    return hydrographs


def condense(grid: Grid, hyd: Hydrograph) -> Hydrograph:
    """Drop empty contributing lists (helper retained for symmetry with
    the Fortran trim paths); returns the input unchanged unless empty."""
    if len(hyd.contributing) != len(hyd.nodes):
        hyd.contributing = [hyd.contributing[j] if j < len(hyd.contributing)
                            else [] for j in range(len(hyd.nodes))]
    return hyd
