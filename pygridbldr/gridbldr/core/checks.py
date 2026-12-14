"""Grid check and conditioning procedures (GRID BUILDER Chapter 3).

- ``closest_nodes``         successive closest node pairs (Info/Skip/
                            Zoom/Relax nodes)
- ``zero_area_elements``    write elements with area <= 0 to prefix.chk
- ``delete_valency4``       remove nodes connected to exactly 4 nodes
- ``relax_grid``            move every non-boundary node to the centroid
                            of its neighbours
- ``relax_chosen``          relax only the chosen subset of nodes

The check procedures mirror the Fortran ``Check`` menu (checkgrid.f90 /
checks.f90).
"""
from __future__ import annotations

import math
from typing import Iterator, List, Optional, Sequence, Tuple

from .grid import Grid
from .connections import node_connections, connected_nodes, is_boundary_node


# ======================================================================
# closest nodes
# ======================================================================
def closest_node_pairs(grid: Grid) -> List[Tuple[int, int, float]]:
    """Return a sorted list of (n1, n2, dist) for all distinct node
    pairs, ordered by increasing distance.

    Only pairs that share no element edge are considered (the Fortran
    routine searches all nodes, but the most useful result ignores
    nodes that are *supposed* to be connected).
    """
    nn = grid.nn
    if nn < 2:
        return []
    # build a set of existing edges
    edges = set()
    for a, b, c in grid.in_:
        for u, v in ((a, b), (b, c), (c, a)):
            if u > v:
                u, v = v, u
            edges.add((u, v))
    pairs = []
    for i in range(nn):
        xi, yi = grid.x[i], grid.y[i]
        for j in range(i + 1, nn):
            if (i + 1, j + 1) in edges:
                continue
            d = math.hypot(xi - grid.x[j], yi - grid.y[j])
            if d > 0:
                pairs.append((i + 1, j + 1, d))
    pairs.sort(key=lambda t: t[2])
    return pairs


def nearest_nodes(grid: Grid, node: int, k: int = 1):
    """Return the ``k`` nodes closest to ``node`` (1-based), excluding
    itself, as a list of (node_number, distance) sorted by distance."""
    if not grid.nn:
        return []
    x, y = grid.x[node - 1], grid.y[node - 1]
    ds = []
    for i in range(grid.nn):
        if i + 1 == node:
            continue
        d = math.hypot(x - grid.x[i], y - grid.y[i])
        ds.append((i + 1, d))
    ds.sort(key=lambda t: t[1])
    return ds[:k]


# ======================================================================
# zero-area elements
# ======================================================================
def zero_area_elements(grid: Grid, tol: float = 1.0e-12) -> List[int]:
    """Return 1-based element numbers whose area magnitude <= ``tol``.

    (GRID BUILDER used the signed area with the convention that valid
    elements are positive; we use the absolute value so the check is
    robust to clockwise ordering produced by some generators.)
    """
    out = []
    for i, (a, b, c) in enumerate(grid.in_, start=1):
        ar = element_area(grid, i)
        if abs(ar) <= tol:
            out.append(i)
    return out


def element_area(grid: Grid, ielem: int) -> float:
    """Signed area of element ``ielem`` (positive = CCW)."""
    a, b, c = grid.in_[ielem - 1]
    return 0.5 * ((grid.x[b - 1] - grid.x[a - 1]) *
                  (grid.y[c - 1] - grid.y[a - 1])
                  - (grid.x[c - 1] - grid.x[a - 1]) *
                  (grid.y[b - 1] - grid.y[a - 1]))


def write_zero_area_list(grid: Grid, prefix: str,
                         tol: float = 1.0e-12) -> List[int]:
    """Write the zero-area element list to ``prefix.chk``."""
    els = zero_area_elements(grid, tol)
    with open(prefix + ".chk", "w") as f:
        if els:
            f.write(f" {len(els)} zero-area elements\n")
            for e in els:
                f.write(f"{e}\n")
        else:
            f.write(" no zero-area elements\n")
    return els


# ======================================================================
# 4-node connections
# ======================================================================
def delete_valency4(grid: Grid) -> List[int]:
    """Delete nodes connected to exactly 4 neighbours (when doing so
    does not create a break in a boundary).

    The 4 elements around the node are reduced to 2.  Returns the list
    of deleted node numbers.

    Port of ``delete_4_node_connections`` (checks.f90).  Only *interior*
    nodes (not on any boundary) are considered, as in the manual.
    """
    deleted = []
    conn = node_connections(grid)
    # candidate nodes in increasing connection count then node number
    candidates = [i + 1 for i, c in enumerate(conn) if len(c) == 4]
    for node in candidates:
        if node in deleted:
            continue
        if is_boundary_node(grid, node):
            continue
        # the 4 neighbours must appear in cyclic order around the node
        neigh = conn[node - 1]
        # find the two elements sharing node and a given neighbour pair
        elems = [i for i, (a, b, c) in enumerate(grid.in_)
                 if node in (a, b, c)]
        if len(elems) != 4:
            continue
        # verify each neighbour is connected to exactly 2 others among
        # the group (so the collapse does not tear the mesh)
        ok = True
        for n in neigh:
            nbr_of_n = [m for m in neigh if m != n and
                        m in connected_nodes(grid, n)]
            if len(nbr_of_n) != 2:
                ok = False
                break
        if not ok:
            continue
        deleted.append(node)
        _collapse_node_4(grid, node, neigh)
    return deleted


def _collapse_node_4(grid: Grid, node: int, neigh: List[int]) -> None:
    """Replace the 4 triangles around ``node`` by 2 triangles,
    effectively removing the node from the mesh."""
    # identify the cyclic order of neighbours by angles around node
    ang = []
    cx, cy = grid.x[node - 1], grid.y[node - 1]
    for n in neigh:
        ang.append((math.degrees(math.atan2(grid.y[n - 1] - cy,
                                            grid.x[n - 1] - cx)), n))
    ang.sort()
    order = [n for _, n in ang]       # CCW order

    # keep elements that do NOT contain node
    keep = [e for e in grid.in_ if node not in e]
    # add the two triangles  (o0, o1, o2) and (o0, o2, o3)
    o0, o1, o2, o3 = order
    keep.append([o0, o1, o2])
    keep.append([o0, o2, o3])

    # renumber the mesh: drop ``node`` by shifting all > node down one.
    new = [0] * (grid.nn + 1)
    for i in range(1, grid.nn + 1):
        new[i] = i if i < node else i - 1
    grid.in_ = [[new[a], new[b], new[c]] for (a, b, c) in keep]
    # remove node data
    i = node - 1
    grid.x.pop(i)
    grid.y.pop(i)
    grid.node_flag.pop(i)
    grid.bc_1.pop(i)
    grid.bc_2.pop(i)
    grid.bc_3.pop(i)
    if grid.nprop:
        grid.nprop.pop(i)
    # update boundary lists
    if grid.obn:
        grid.obn = [0] + [new[n] for n in grid.obn[1:]]
        if grid.obn:
            grid.obn[0] = grid.obn[-1]
    for a, bn in enumerate(grid.bn):
        if not bn:
            continue
        closed = bn[0] == bn[-1]
        lst = [new[n] for n in (bn[1:] if closed else bn[:])]
        if closed:
            lst += [lst[0]]
        grid.bn[a] = lst


# ======================================================================
# relax
# ======================================================================
def relax_grid(grid: Grid, progress=None):
    """Move every non-boundary node to the centroid of the nodes it is
    connected to (one smoothing pass).

    Nodes on the outer or any area boundary are fixed.

    Because connectivity is read from the element table, the operation
    can be repeated (each pass uses the *previous* coordinates so the
    result converges to a Laplacian smooth).
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    conn = node_connections(grid)
    now = list(range(grid.nn))
    nn = grid.nn
    newx = grid.x[:]
    newy = grid.y[:]
    moved = 0
    for node in range(1, nn + 1):
        if is_boundary_node(grid, node):
            continue
        nb = conn[node - 1]
        if not nb:
            continue
        newx[node - 1] = sum(grid.x[n - 1] for n in nb) / len(nb)
        newy[node - 1] = sum(grid.y[n - 1] for n in nb) / len(nb)
        moved += 1
    grid.x, grid.y = newx, newy
    progress(100, f"Relaxed {moved} nodes")
    return moved


def relax_chosen(grid: Grid, chosen: Sequence[int], progress=None) -> int:
    """Relax only the chosen subset of nodes (which must not contain
    boundary nodes)."""
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    conn = node_connections(grid)
    chosen_set = set(int(c) for c in chosen if not is_boundary_node(grid, c))
    newx = grid.x[:]
    newy = grid.y[:]
    moved = 0
    for node in chosen_set:
        nb = conn[node - 1]
        if not nb:
            continue
        newx[node - 1] = sum(grid.x[n - 1] for n in nb) / len(nb)
        newy[node - 1] = sum(grid.y[n - 1] for n in nb) / len(nb)
        moved += 1
    grid.x, grid.y = newx, newy
    progress(100, f"Relaxed {moved} chosen nodes")
    return moved
