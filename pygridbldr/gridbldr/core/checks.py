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
from . import iofmt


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
# delete element / node  (del.f90 delete_el / delete_nd)
# ======================================================================
def delete_el(grid: Grid, l1: int) -> None:
    """Delete element ``l1`` by moving the last element into its place
    (``delete_el``, del.f90:89).

    The connectivity of the last element (``ne``), its area number and
    element property are copied into element ``l1`` (the original
    ``del.f90`` moves ``in``/``elem``/``el_area``; here ``eprop`` is
    preserved too) and every edge segment referencing ``ne`` is
    redirected to ``l1``.
    """
    if not (1 <= l1 <= grid.ne):
        raise ValueError(f"delete_el: element {l1} out of range")
    ne = grid.ne
    if l1 < ne:
        grid.in_[l1 - 1] = grid.in_[ne - 1][:]
        grid.el_area[l1 - 1] = grid.el_area[ne - 1]
        if len(grid.eprop) == ne:
            grid.eprop[l1 - 1] = grid.eprop[ne - 1]
    # rewrite segments referencing the old last element
    for s in (getattr(grid, "_edge_segs", None) or []):
        if s[2] == ne:
            s[2] = l1
        if s[3] == ne:
            s[3] = l1
    grid.in_.pop()
    grid.el_area.pop()
    if len(grid.eprop) == ne:
        grid.eprop.pop()
    elif len(grid.eprop) > 0:
        grid.eprop.pop()
    # drop cached segments so they are recomputed
    grid._edge_segs = None


def delete_nd(grid: Grid, n1: int) -> None:
    """Delete node ``n1`` by moving the last node into its place
    (``delete_nd``, del.f90:110).

    The last node's coordinates, flags and bc values are copied into
    node ``n1`` and every element / edge segment referencing the last
    node is redirected to ``n1``.
    """
    if not (1 <= n1 <= grid.nn):
        raise ValueError(f"delete_nd: node {n1} out of range")
    nn = grid.nn
    if n1 < nn:
        grid.x[n1 - 1] = grid.x[nn - 1]
        grid.y[n1 - 1] = grid.y[nn - 1]
        grid.node_flag[n1 - 1] = grid.node_flag[nn - 1]
        grid.bc_1[n1 - 1] = grid.bc_1[nn - 1]
        grid.bc_2[n1 - 1] = grid.bc_2[nn - 1]
        grid.bc_3[n1 - 1] = grid.bc_3[nn - 1]
        if len(grid.nprop) == nn:
            grid.nprop[n1 - 1] = grid.nprop[nn - 1]
        for e in grid.in_:
            if e[0] == nn:
                e[0] = n1
            if e[1] == nn:
                e[1] = n1
            if e[2] == nn:
                e[2] = n1
        for s in (getattr(grid, "_edge_segs", None) or []):
            if s[0] == nn:
                s[0] = n1
            if s[1] == nn:
                s[1] = n1
    grid.x.pop()
    grid.y.pop()
    grid.node_flag.pop()
    grid.bc_1.pop()
    grid.bc_2.pop()
    grid.bc_3.pop()
    if len(grid.nprop) > 0:
        grid.nprop.pop()
    # fix the outer boundary list (which stores node numbers):
    # old node ``n1`` is gone, the last node ``nn`` now lives at slot
    # ``n1``, so drop every ``n1`` and remap ``nn`` -> ``n1``; the
    # lists keep the wrap convention first == last.
    if grid.obn:
        core = [n1 if n == nn else n for n in grid.obn[1:] if n != n1]
        grid.obn = (core + [core[0]]) if core else [0]
    for a, bn in enumerate(grid.bn):
        if not bn:
            continue
        core = [n1 if n == nn else n for n in bn[1:] if n != n1]
        grid.bn[a] = (core + [core[0]]) if core else [0]
    grid._edge_segs = None


# ======================================================================
# fix short segments  (gen2.f90 fix_short_segs_batch / propose_drop_node)
# ======================================================================
def propose_drop_node(grid: Grid, nd1: int, nd2: int) -> bool:
    """Drop one of the two end nodes of a short segment (grid side of
    ``propose_drop_node``, gen2.f90:1768).

    Keeps ``nd1``, drops ``nd2``:

    - ``nd1`` is moved to the midpoint of ``nd1``--``nd2``;
    - ``nd2`` is *replaced by the last node* ``nn`` (swap-with-last,
      so the node count drops by one) and every area/outer boundary
      list entry equal to ``nn`` is rewritten to ``nd2``;
    - each area boundary list containing the original ``nd2`` either
      removes it (where ``nd1`` is also present) or renames it to
      ``nd1``.

    Returns False (leaves the mesh unchanged) if either end belongs to
    a boundary (outer or any area) that has only 3 boundary nodes and
    contains *both* nodes -- dropping either would leave a degenerate
    triangle.

    Note: the element table is *not* updated (the Fortran runs this
    before the interior is generated; callers are expected to re-run
    the generator after dropping boundary nodes).
    """
    if not (1 <= nd1 <= grid.nn and 1 <= nd2 <= grid.nn):
        raise ValueError("propose_drop_node: node out of range")
    nn = grid.nn

    # helper: list of boundary node numbers (Fortran uses 1..nbn, wrap
    # entry 0 == entry nbn so it can simply be ignored)
    def _nodes(lst):
        return lst[1:]

    # outer boundary with 3 boundary nodes: refuse if both present
    obn_nodes = _nodes(grid.obn) if grid.obn else []
    if len(obn_nodes) == 3 and nd1 in obn_nodes and nd2 in obn_nodes:
        return False
    # any area with 3 boundary nodes: refuse if both present
    for a in range(1, grid.area + 1):
        nodes = _nodes(grid.bn[a - 1])
        if len(nodes) == 3 and nd1 in nodes and nd2 in nodes:
            return False

    # ---- rewrite every area boundary list ---------------------------
    for a in range(1, grid.area + 1):
        lst = grid.bn[a - 1]
        # Fortran bn(k,0..nbn) with wrap bn(0)=bn(nbn); here we keep the
        # closed list wrapped (first == last)
        closed = len(lst) >= 2 and lst[0] == lst[-1]
        core = lst[1:] if closed else list(lst)
        has_1 = nd1 in core
        has_2 = nd2 in core
        if has_1 and has_2:
            core = [n for n in core if n != nd2]     # drop nd2
        elif has_2 and not has_1:
            core = [nd1 if n == nd2 else n for n in core]
        # else: has nd1 only, or neither -- nothing to do
        grid.bn[a - 1] = (core + [core[0]]) if core else [0]

    # ---- move nd1 to the midpoint; nd2 becomes the last node -------
    grid.x[nd1 - 1] = 0.5 * (grid.x[nd1 - 1] + grid.x[nd2 - 1])
    grid.y[nd1 - 1] = 0.5 * (grid.y[nd1 - 1] + grid.y[nd2 - 1])
    grid.x[nd2 - 1] = grid.x[nn - 1]
    grid.y[nd2 - 1] = grid.y[nn - 1]
    grid.node_flag[nd2 - 1] = grid.node_flag[nn - 1]
    grid.bc_1[nd2 - 1] = grid.bc_1[nn - 1]
    grid.bc_2[nd2 - 1] = grid.bc_2[nn - 1]
    grid.bc_3[nd2 - 1] = grid.bc_3[nn - 1]
    if len(grid.nprop) == grid.nn:
        grid.nprop[nd2 - 1] = grid.nprop[nn - 1]

    # area lists that contained nn are renumbered to nd2 (and the
    # chosen flag is copied like the Fortran clear/set dance)
    def _renum_last(lst):
        if not lst:
            return lst
        out = []
        for n in lst:
            if n == nn:
                out.append(nd2)
                if not (grid.node_flag[nn - 1] & (1 << iofmt.CHOSEN)):
                    grid.node_flag[nd2 - 1] &= ~(1 << iofmt.CHOSEN)
            else:
                out.append(n)
        return out

    for a in range(1, grid.area + 1):
        grid.bn[a - 1] = _renum_last(grid.bn[a - 1])

    # ---- rewrite the outer boundary list ----------------------------
    if grid.obn:
        core = _nodes(grid.obn)
        has_1 = nd1 in core
        has_2 = nd2 in core
        if has_1 and has_2:
            core = [n for n in core if n != nd2]
        elif has_2 and not has_1:
            core = [nd1 if n == nd2 else n for n in core]
        core = _renum_last(core)
        grid.obn = (core + [core[0]]) if core else [0]

    # drop the last node's data (swap-with-last removes it)
    grid.x.pop()
    grid.y.pop()
    grid.node_flag.pop()
    grid.bc_1.pop()
    grid.bc_2.pop()
    grid.bc_3.pop()
    if len(grid.nprop) > 0:
        grid.nprop.pop()
    grid._edge_segs = None
    return True


def fix_short_segs_batch(grid: Grid, segl: float, progress=None) -> int:
    """Remove boundary segments shorter than ``segl`` by dropping one
    of their end nodes (``fix_short_segs_batch``, gen2.f90:2131).

    Chooses only segments whose *end nodes* are both CHOSEN (the Gen
    Edit menu picks them first).  For every such segment shorter than
    ``segl_user`` with neither node already dropped in this pass,
    ``propose_drop_node`` is applied.  Repeats passes until the
    segment count stabilises (each pass recomputes the boundary
    segments from the area lists, exactly as the Fortran
    ``calc_segments`` does).

    Returns the number of nodes dropped.
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    ch = 1 << iofmt.CHOSEN
    total = 0
    prev_nseg = None
    pass_no = 0
    while True:
        segs = grid.calc_segments()
        nseg = len(segs)
        if prev_nseg is not None and nseg == prev_nseg:
            break
        prev_nseg = nseg
        pass_no += 1
        dropped = {}
        for i, (q, r, _a1, _a2) in enumerate(segs, start=1):
            nd_a, nd_b = q, r
            # a previous drop in this pass swapped the last node away,
            # so stale references to the old nn may exceed the new nn
            if nd_a > grid.nn or nd_b > grid.nn:
                continue
            if (grid.node_flag[nd_a - 1] & ch) and \
                    (grid.node_flag[nd_b - 1] & ch):
                if not dropped.get(nd_a) and not dropped.get(nd_b):
                    seg_l = math.hypot(grid.x[nd_a - 1] - grid.x[nd_b - 1],
                                       grid.y[nd_a - 1] - grid.y[nd_b - 1])
                    if seg_l < segl:
                        n_dropped = propose_drop_node(grid, nd_a, nd_b)
                        if n_dropped:
                            # the Fortran marks nd_b and the *new* last
                            # node (nd2 == old nn) as dropped
                            dropped[nd_b] = True
                            total += 1
            progress(int(i / nseg * 100) if nseg else 100,
                     f"Drop short segments, pass {pass_no}")
    return total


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
