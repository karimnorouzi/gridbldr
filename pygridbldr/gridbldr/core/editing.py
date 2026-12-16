"""Mesh editing procedures (GRID BUILDER Chapter 6).

Implements the library-side of the Edit menu operations:

- ``move_node``             Edit/Node/Move (also used by Gen Edit/
                            Move node)
- ``trim_elements``         Edit/Mesh/Trim - remove chosen elements
- ``trim_by_nodes``         Edit/Mesh/Trim(Node chosen)
- ``refine_elements``       Edit/Element/Refine - subdivide each chosen
                            element into 4 (mid-edge nodes) and the
                            elements on the boundary of the chosen
                            region into 2
- ``property transforms``   Edit/Node: Assign, Transform (linear,
                            log, exp...)
- ``nprop_from_eprop`` / ``eprop_from_nprop`` (averaging)
- ``nprop_relax``           Edit/Node/Xtras -> Relax NPROP surface
- ``max_angle_to_eprop``    Edit/Element/Xtras -> Max angle -> EPROP
- ``normalize_origin``      Edit/Node/Xtras -> Set origin at xmin,ymin

The refinement scheme mirrors the Fortran ``refine`` (refine.f90) which
performs a longest-edge bisection; the simpler and more standard 1->4
subdivision is provided here (both keep the mesh conforming).
"""
from __future__ import annotations

import math
from typing import Dict, List, Optional, Sequence, Set, Tuple

from .grid import Grid
from .connections import (node_connections, bandwidth,
                          is_boundary_node)
from . import geometry
from . import iofmt


# ======================================================================
# node move
# ======================================================================
def move_node(grid: Grid, node: int, x: float, y: float,
              update_boundaries: bool = True) -> None:
    """Move ``node`` to (x, y).  Optionally refresh boundary-list wrap
    (coordinates are not stored in the boundary lists, so this is only
    needed to keep the invariant bn[0]==bn[-1])."""
    if not (1 <= node <= grid.nn):
        raise ValueError(f"node {node} out of range")
    grid.x[node - 1] = float(x)
    grid.y[node - 1] = float(y)


# ======================================================================
# trim
# ======================================================================
def trim_elements(grid: Grid, chosen: Sequence[int]) -> int:
    """Remove the chosen element numbers (1-based) from the mesh.

    Returns the number of elements removed.
    """
    chosen_set = set(int(e) for e in chosen)
    if not chosen_set:
        return 0
    keep = [(e, grid.el_area[i - 1] if i <= len(grid.el_area) else 1,
             grid.eprop[i - 1] if i <= len(grid.eprop) else 0.0)
            for i, e in enumerate(grid.in_, start=1)
            if i not in chosen_set]
    grid.in_ = [e for e, _, _ in keep]
    grid.el_area = [a for _, a, _ in keep]
    grid.eprop = [p for _, _, p in keep]
    return len(chosen_set)


def trim_by_nodes(grid: Grid, chosen_nodes: Sequence[int]) -> int:
    """Remove every element containing any chosen node."""
    chosen_set = set(int(n) for n in chosen_nodes)
    keep = []
    removed = 0
    for i, (a, b, c) in enumerate(grid.in_, start=1):
        if a in chosen_set or b in chosen_set or c in chosen_set:
            removed += 1
        else:
            keep.append((i, a, b, c,
                         grid.el_area[i - 1] if i <= len(grid.el_area)
                         else 1,
                         grid.eprop[i - 1] if i <= len(grid.eprop)
                         else 0.0))
    grid.in_ = [[a, b, c] for _, a, b, c, _, _ in keep]
    grid.el_area = [a for _, _, _, _, a, _ in keep]
    grid.eprop = [p for _, _, _, _, _, p in keep]
    return removed


# ======================================================================
# expand chosen  (nd.f90 expand_n_chosen / el.f90 expand_e_chosen)
# ======================================================================
def expand_n_chosen(grid: Grid) -> int:
    """Expand the chosen-node set to include every node of any element
    that already has a chosen node (``expand_n_chosen``, nd.f90:252).

    The result is a set of node *clusters*: if an element has one
    chosen node then all three of its corners become chosen, and this
    is repeated over all elements (the Fortran does two passes through
    the element table).  Returns the number of newly chosen nodes.
    """
    ch = 1 << iofmt.CHOSEN
    before = sum(1 for f in grid.node_flag if f & ch)
    flag = [False] * grid.nn
    for a, b, c in grid.in_:
        if (grid.node_flag[a - 1] & ch) or (grid.node_flag[b - 1] & ch) \
                or (grid.node_flag[c - 1] & ch):
            flag[a - 1] = flag[b - 1] = flag[c - 1] = True
    for i in range(grid.nn):
        if flag[i]:
            grid.node_flag[i] |= ch
    return sum(1 for f in grid.node_flag if f & ch) - before


def expand_e_chosen(grid: Grid) -> int:
    """Expand the chosen-element set (``expand_e_chosen``, el.f90:696).

    First every chosen element's three nodes become chosen; then every
    element that touches a chosen node becomes chosen.  Returns the
    number of newly chosen elements.
    """
    ch = 1 << iofmt.CHOSEN
    # chosen elements -> choose their nodes
    for i, (a, b, c) in enumerate(grid.in_):
        if len(grid.elem_flag) >= i and grid.elem_flag[i - 1] & ch:
            grid.node_flag[a - 1] |= ch
            grid.node_flag[b - 1] |= ch
            grid.node_flag[c - 1] |= ch
    # chosen nodes -> choose their elements
    before = sum(1 for f in grid.elem_flag if f & ch) if grid.elem_flag \
        else 0
    added = 0
    for i, (a, b, c) in enumerate(grid.in_):
        if (grid.node_flag[a - 1] & ch) or (grid.node_flag[b - 1] & ch) \
                or (grid.node_flag[c - 1] & ch):
            if len(grid.elem_flag) < grid.ne:
                grid.elem_flag = [0] * grid.ne
            if not (grid.elem_flag[i] & ch):
                added += 1
            grid.elem_flag[i] |= ch
    return added


# ======================================================================
# combine elements  (del.f90 combine_els)
# ======================================================================
def combine_els(grid: Grid, i: int, l1: int, l2: int
                ) -> Tuple[int, int, int]:
    """Combine two elements ``l1``/``l2`` that share node ``i``.

    Port of ``combine_els`` (del.f90:134).  The two triangles ``l1``
    and ``l2`` are replaced by the single triangle ``(n1,n2,n3)`` which
    is written back into element ``l1``; every segment referencing
    ``l2`` is redirected to ``l1``.

    ``l1 = (i, nu, ndl)``, ``l2`` is the second triangle around ``i``;
    the combined triangle is one of the two ways the four nodes can be
    ordered.  Returns ``(n1, n2, n3)``, the new connectivity of element
    ``l1``.  The caller is responsible for deleting element ``l2`` and
    any now-unused segments/nodes (see :func:`delete_valency4`).
    """
    if not (1 <= l1 <= grid.ne and 1 <= l2 <= grid.ne):
        raise ValueError("combine_els: element out of range")
    i11, i12, i13 = grid.in_[l1 - 1]
    i21, i22, i23 = grid.in_[l2 - 1]
    if i11 == i:
        nu, ndl = i12, i13
    elif i12 == i:
        nu, ndl = i13, i11
    else:
        nu, ndl = i11, i12

    if i21 == i:
        if i22 == ndl:
            n1, n2, n3 = nu, ndl, i23
        else:
            n1, n2, n3 = i22, nu, ndl
    elif i22 == i:
        if i23 == ndl:
            n1, n2, n3 = nu, ndl, i21
        else:
            n1, n2, n3 = i23, nu, ndl
    else:                       # i23 == i
        if i21 == ndl:
            n1, n2, n3 = nu, ndl, i22
        else:
            n1, n2, n3 = i21, nu, ndl

    grid.in_[l1 - 1] = [n1, n2, n3]
    # keep the area / property of element l1 (the Fortran leaves l1's)
    # drop any cached edge/segment data so they are recomputed
    grid._edge_segs = None
    return n1, n2, n3


# ======================================================================
# refine (1->4 subdivision)
# ======================================================================
def refine_elements(grid: Grid, chosen: Sequence[int],
                    progress=None) -> int:
    """Subdivide each chosen element into 4 by inserting mid-edge nodes.

    To keep the mesh conforming, an edge shared by a refined and an
    unrefined element is split once: the unrefined neighbour is split
    into 2 triangles.

    Returns the number of elements added.
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    chosen_set = set(int(e) for e in chosen)
    if not chosen_set:
        return 0
    ne = grid.ne
    # validate
    for e in chosen_set:
        if not (1 <= e <= ne):
            raise ValueError(f"element {e} out of range")

    # ---- pass 1: classify edges ------------------------------------
    # key: (min node, max node) -> whether the edge is to be cut
    cut_edges: Set[Tuple[int, int]] = set()
    for i in chosen_set:
        a, b, c = grid.in_[i - 1]
        for u, v in ((a, b), (b, c), (c, a)):
            cut_edges.add((u, v) if u < v else (v, u))

    # ---- pass 2: add mid-edge nodes --------------------------------
    # The original grid's nodes that lie on cut edges become parents.
    mid: Dict[Tuple[int, int], int] = {}
    nn = grid.nn
    for u, v in cut_edges:
        if (u, v) not in mid and (v, u) not in mid:
            key = (u, v) if u < v else (v, u)
            mx = 0.5 * (grid.x[u - 1] + grid.x[v - 1])
            my = 0.5 * (grid.y[u - 1] + grid.y[v - 1])
            nn += 1
            mid[key] = nn
            grid.add_node(mx, my)

    def mid_node(u: int, v: int) -> int:
        key = (u, v) if u < v else (v, u)
        return mid[key]

    # ---- pass 3: build new element table ---------------------------
    new_in = []
    new_area = []
    new_eprop = []
    for i, (a, b, c) in enumerate(grid.in_, start=1):
        area = grid.el_area[i - 1] if i <= len(grid.el_area) else 1
        ep = grid.eprop[i - 1] if i <= len(grid.eprop) else 0.0
        if i in chosen_set:
            # 4-way split
            ab = mid_node(a, b)
            bc = mid_node(b, c)
            ca = mid_node(c, a)
            new_in.append([a, ab, ca])
            new_in.append([ab, b, bc])
            new_in.append([ca, bc, c])
            new_in.append([ab, bc, ca])
            for _ in range(4):
                new_area.append(area)
                new_eprop.append(ep)
        else:
            # count cut edges on this element
            cuts = [1 if (x, y) in cut_edges or (y, x) in cut_edges else 0
                    for x, y in ((a, b), (b, c), (c, a))]
            ncut = sum(cuts)
            if ncut == 0:
                new_in.append([a, b, c])
                new_area.append(area)
                new_eprop.append(ep)
            elif ncut == 1:
                # one edge cut -> split into 2
                if cuts[0]:
                    ab = mid_node(a, b)
                    new_in.append([a, ab, c])
                    new_in.append([ab, b, c])
                elif cuts[1]:
                    bc = mid_node(b, c)
                    new_in.append([a, b, bc])
                    new_in.append([a, bc, c])
                else:
                    ca = mid_node(c, a)
                    new_in.append([a, b, ca])
                    new_in.append([b, c, ca])
                new_area.append(area)
                new_area.append(area)
                new_eprop.append(ep)
                new_eprop.append(ep)
            elif ncut == 2:
                # two cut edges -> the corner between them is split
                # away:  3 triangles (a,ab,ca)(ab,b,bc)(ab,bc,ca) etc.
                if not cuts[0]:          # a-b not cut, b-c and c-a cut
                    bc = mid_node(b, c)
                    ca = mid_node(c, a)
                    new_in.append([a, b, ca])
                    new_in.append([b, bc, ca])
                elif not cuts[1]:        # b-c not cut
                    ca = mid_node(c, a)
                    ab = mid_node(a, b)
                    new_in.append([b, c, ab])
                    new_in.append([c, ca, ab])
                else:                    # c-a not cut
                    ab = mid_node(a, b)
                    bc = mid_node(b, c)
                    new_in.append([c, a, bc])
                    new_in.append([a, ab, bc])
                new_area.append(area)
                new_area.append(area)
                new_eprop.append(ep)
                new_eprop.append(ep)
            else:
                # all three cut, but element not chosen: cannot happen
                # (if all edges cut then this element shares a cut edge
                #  and a neighbour refines it; but a 3-cut element must
                #  itself be chosen).  Keep as-is defensively.
                new_in.append([a, b, c])
                new_area.append(area)
                new_eprop.append(ep)

    grid.in_ = new_in
    grid.el_area = new_area
    grid.eprop = new_eprop
    added = len(new_in) - ne
    progress(100, f"Refined: {len(chosen_set)} elements -> "
                  f"{len(new_in)} elements")
    return added


# ======================================================================
# property helpers
# ======================================================================
def assign_nprop(grid: Grid, chosen: Sequence[int], value: float) -> None:
    """Set the nodal property of the chosen nodes to ``value``."""
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    for n in chosen:
        grid.nprop[n - 1] = value


def assign_eprop(grid: Grid, chosen: Sequence[int], value: float) -> None:
    """Set the element property of the chosen elements to ``value``."""
    if not grid.eprop:
        grid.eprop = [0.0] * grid.ne
    for e in chosen:
        grid.eprop[e - 1] = value


def transform_nprop(grid: Grid, chosen: Sequence[int], op: str,
                   const: float = 0.0,
                   arg: float = 0.0) -> None:
    """Transform nodal property of chosen nodes.

    ``op`` in {"add", "multiply", "log", "exp", "pow", "subtract",
    "divide"}.
    """
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    for n in chosen:
        v = grid.nprop[n - 1]
        if op == "add":
            v += const
        elif op == "subtract":
            v -= const
        elif op == "multiply":
            v *= const
        elif op == "divide":
            v /= const
        elif op == "log":
            v = math.log(max(v, 1e-30))
        elif op == "exp":
            v = math.exp(v)
        elif op == "pow":
            v = v ** const
        else:
            raise ValueError(f"unknown transform {op}")
        grid.nprop[n - 1] = v


def transform_eprop(grid: Grid, chosen: Sequence[int], op: str,
                    const: float = 0.0) -> None:
    if not grid.eprop:
        grid.eprop = [0.0] * grid.ne
    for e in chosen:
        v = grid.eprop[e - 1]
        if op == "add":
            v += const
        elif op == "multiply":
            v *= const
        elif op == "log":
            v = math.log(max(v, 1e-30))
        elif op == "exp":
            v = math.exp(v)
        elif op == "pow":
            v = v ** const
        else:
            raise ValueError(f"unknown transform {op}")
        grid.eprop[e - 1] = v


def nprop_from_eprop(grid: Grid) -> None:
    """Create nodal property = average of the element property over all
    elements meeting at the node."""
    vals = [0.0] * grid.nn
    counts = [0] * grid.nn
    for i, (a, b, c) in enumerate(grid.in_):
        v = grid.eprop[i - 1] if i <= len(grid.eprop) else 0.0
        for n in (a, b, c):
            vals[n - 1] += v
            counts[n - 1] += 1
    grid.nprop = [vals[i] / counts[i] if counts[i] else 0.0
                  for i in range(grid.nn)]


def eprop_from_nprop(grid: Grid) -> None:
    """Create element property = average of the nodal property over the
    three corners."""
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    grid.eprop = []
    for a, b, c in grid.in_:
        grid.eprop.append((grid.nprop[a - 1] + grid.nprop[b - 1]
                           + grid.nprop[c - 1]) / 3.0)


def eprop_from_area(grid: Grid) -> None:
    """Set element property = element area number."""
    grid.eprop = [float(a) for a in grid.el_area]


def area_from_eprop(grid: Grid) -> None:
    """Set element area numbers from element property (must be ints)."""
    for i, v in enumerate(grid.eprop):
        if abs(v - round(v)) > 1e-8:
            raise ValueError(
                f"element {i + 1} property {v} is not an integer")
        grid.el_area[i] = int(round(v))


def nprop_relax(grid: Grid, chosen: Optional[Sequence[int]] = None) -> None:
    """Smooth the nodal property function (Edit/Node/Xtras ->
    Relax NPROP surface)."""
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    conn = node_connections(grid)
    chosen_set = set(chosen) if chosen is not None else None
    new = grid.nprop[:]
    for i in range(grid.nn):
        if chosen_set is not None and (i + 1) not in chosen_set:
            continue
        nb = conn[i]
        if nb:
            new[i] = sum(grid.nprop[n - 1] for n in nb) / len(nb)
    grid.nprop = new


def max_angle_to_eprop(grid: Grid) -> None:
    """For each element, save the maximum interior angle (degrees)."""
    grid.eprop = []
    for a, b, c in grid.in_:
        mx = 0.0
        for u, v, w in ((a, b, c), (b, c, a), (c, a, b)):
            ang = _interior_angle(grid, u, v, w)
            mx = max(mx, ang)
        grid.eprop.append(mx)


def _interior_angle(grid: Grid, u: int, v: int, w: int) -> float:
    """Angle at vertex v of triangle (u,v,w), in degrees."""
    x1, y1 = grid.x[u - 1], grid.y[u - 1]
    x2, y2 = grid.x[v - 1], grid.y[v - 1]
    x3, y3 = grid.x[w - 1], grid.y[w - 1]
    v1x, v1y = x1 - x2, y1 - y2
    v2x, v2y = x3 - x2, y3 - y2
    dot = v1x * v2x + v1y * v2y
    l1 = math.hypot(v1x, v1y)
    l2 = math.hypot(v2x, v2y)
    if l1 == 0 or l2 == 0:
        return 0.0
    c = max(-1.0, min(1.0, dot / (l1 * l2)))
    return math.degrees(math.acos(c))


def normalize_origin(grid: Grid) -> None:
    """Translate so that xmin, ymin become 0 (Edit/Node/Xtras)."""
    if grid.nn == 0:
        return
    xmin = grid.xmin
    ymin = grid.ymin
    for i in range(grid.nn):
        grid.x[i] -= xmin
        grid.y[i] -= ymin


def pressure_head_from_nprop(grid: Grid) -> None:
    """Convert head to pressure head: nprop = nprop - y (cross-sections)."""
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    for i in range(grid.nn):
        grid.nprop[i] -= grid.y[i]


def toggle_hole(grid: Grid, x: float, y: float,
                progress=None) -> int:
    """Toggle whether the area containing (x, y) is a hole.

    Library-side port of the mouse-driven ``make_hole`` (gen.f90:661):
    the area whose boundary polygon contains the point has its
    ``hole`` flag inverted (``hole(i) = .not. hole(i)``).

    Returns the 1-based area number that was toggled, or 0 if the
    point lies in no area.
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    for a in range(1, grid.area + 1):
        if grid.in_area(a, x, y):
            grid.hole[a - 1] = not grid.hole[a - 1]
            progress(100, f"Area {a} hole = {grid.hole[a - 1]}")
            return a
    return 0


def set_hole(grid: Grid, area: int, hole: bool) -> None:
    """Set the hole flag of ``area`` directly (the non-interactive
    counterpart of ``make_hole``)."""
    if not (1 <= area <= grid.area):
        raise ValueError(f"set_hole: area {area} out of range")
    grid.hole[area - 1] = bool(hole)


# ======================================================================
# Edit/Element/Xtras (el.f90 elem_xtras_menu)
# ======================================================================
def nprop_gradient_to_eprop(grid: Grid) -> None:
    """Calculate gradient from nprop.

    For each element the absolute value of the gradient along each of
    the three sides is computed and the maximum is stored as the element
    property (``nprop_gradient2eprop``, el.f90:759).

    The original is described as "an extremely crude gradient calc":
        g1 = abs((p1 - p2) / d12),  g2 = abs((p2 - p3) / d23),
        g3 = abs((p3 - p1) / d31),  eprop = max(g1, g2, g3)
    """
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    grid.eprop = []
    for l in range(grid.ne):
        a, b, c = grid.in_[l]
        p1 = grid.nprop[a - 1] - grid.nprop[b - 1]
        d1 = math.hypot(grid.x[a - 1] - grid.x[b - 1],
                        grid.y[a - 1] - grid.y[b - 1])
        g1 = abs(p1 / d1) if d1 > 1e-30 else 0.0
        p2 = grid.nprop[b - 1] - grid.nprop[c - 1]
        d2 = math.hypot(grid.x[b - 1] - grid.x[c - 1],
                        grid.y[b - 1] - grid.y[c - 1])
        g2 = abs(p2 / d2) if d2 > 1e-30 else 0.0
        p3 = grid.nprop[c - 1] - grid.nprop[a - 1]
        d3 = math.hypot(grid.x[c - 1] - grid.x[a - 1],
                        grid.y[c - 1] - grid.y[a - 1])
        g3 = abs(p3 / d3) if d3 > 1e-30 else 0.0
        grid.eprop.append(max(g1, g2, g3))


def write_chosen_elements_as_quads(grid: Grid, prefix: str,
                                   name: str = "chosen elements") -> str:
    """Write the chosen elements as a Grid Builder ``.echos.`` file.

    Port of ``sechos_gms_quads`` (el.f90:2755).  The option assumes the
    mesh is constructed such that triangles 1,2 form a rectangle then
    3,4 etc.; every *pair* of elements (1-2, 3-4, ...) is tested against
    the chosen-element set and one logical per pair is written.

    The file name is ``<prefix>.np_ech_as_quads.<name>`` and the format
    is the binary ``.echos.`` layout::

        name                            (character(80), padded)
        (togon(i), i = 1, ne/2)         (one Fortran logical per pair)
    """
    import struct

    pairs = list(range(1, grid.ne + 1, 2)) if grid.ne % 2 == 0 \
        else list(range(1, grid.ne, 2))
    togon = []
    chosen_set = set(
        i for i in range(1, grid.ne + 1)
        if len(grid.elem_flag) >= i and
        grid.elem_flag[i - 1] & (1 << iofmt.CHOSEN))
    for p in range(1, grid.ne, 2):
        if p in chosen_set:
            togon.append(True)
        else:
            togon.append(False)

    path = f"{prefix}.np_ech_as_quads.{name}"
    with open(path, "wb") as f:
        iofmt._wr_record(f, name.encode("ascii").ljust(80, b" "))
        # Fortran logical: .TRUE. = -1, .FALSE. = 0 (int32)
        payload = b"".join(struct.pack("<i", -1 if b else 0) for b in togon)
        iofmt._wr_record(f, payload)
    return path


# ======================================================================
# Edit/Segments -> Split mesh (segs.f90 split_mesh)
# ======================================================================
def split_mesh(grid: Grid, wall: Sequence[Tuple[int, int]],
               progress=None) -> int:
    """Split the mesh along a continuous line of chosen segments,
    creating duplicate nodes along the wall (a cutoff wall).

    Mirrors ``split_mesh`` in segs.f90:

    - ``wall`` is an ordered list of 1-based node pairs making up the
      segment chain (at least 2 segments / 3 nodes).
    - the chain must be *one* continuous line: its interior degree-2
      nodes are the only nodes already on the chain; the two end nodes
      are the only chain endpoints (checked).
    - the first and last edges are extrapolated to the ``xmin``/``xmax``
      box sides, the wall is closed along the outer boundary ``obn``
      into a polygon, and every element whose centroid lies inside it
      is marked.
    - each wall node ``n`` is duplicated (a new node with the same
      coordinates) and the copy replaces ``n`` in all chosen elements.

    Returns the number of new (duplicate) nodes created.
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    wall = [(int(a), int(b)) for a, b in wall]
    if len(wall) < 2:
        raise ValueError("Must choose at least 2 contiguous segments")

    # ---- ordered chain of nodes: nlist(1..nnlist) ------------------
    # The wall consists of segments (n1,n2); build the ordered node
    # path.  It starts at a node that appears only once (an endpoint).
    from collections import Counter
    cnt = Counter()
    adj = {}
    for a, b in wall:
        cnt[a] += 1
        cnt[b] += 1
        adj.setdefault(a, []).append(b)
        adj.setdefault(b, []).append(a)
    endpoints = [n for n, c in cnt.items() if c == 1]
    if len(endpoints) != 2:
        raise ValueError(
            "More than one set of contiguous segments chosen")
    # walk the chain from one endpoint to the other
    nlist = [endpoints[0]]
    cur = endpoints[0]
    prev = None
    while True:
        nxt = None
        for n in adj.get(cur, []):
            if n != prev:
                nxt = n
                break
        if nxt is None:
            break
        nlist.append(nxt)
        prev, cur = cur, nxt
        if cur == endpoints[1]:
            break
        if len(nlist) > len(wall) + 1:
            break
    nnlist = len(nlist)
    if nnlist < 3:
        raise ValueError("Must choose at least 2 contiguous segments")
    if nnlist != len(wall) + 1:
        raise ValueError("More than one set of contiguous segments chosen")

    # ---- build the polygon: wall + outer boundary closure ----------
    # The polygon starts as the ordered chain itself; the chain ends
    # are extrapolated to the vertical box sides only to *find* the
    # nearest outer-boundary nodes n1/n2 that close the polygon along
    # the boundary (the Fortran does the same).
    xpoly = [grid.x[n - 1] for n in nlist]
    ypoly = [grid.y[n - 1] for n in nlist]
    xmin, xmax = grid.xmin, grid.xmax

    def _extend(p1, p2, xedge):
        """Extrapolate the wall from p2->p1 to the vertical box side at
        x=xedge; return (x,y) of the intersection."""
        x1, y1 = grid.x[p1 - 1], grid.y[p1 - 1]   # second point
        x2, y2 = grid.x[p2 - 1], grid.y[p2 - 1]   # first point (end)
        if x2 == x1:
            return (xedge, y2)
        # ytest = (y2-y1)/(x2-x1)*(xedge-x1)+y1
        ytest = (y2 - y1) / (x2 - x1) * (xedge - x1) + y1
        return (xedge, ytest)

    # extend the first segment (nlist[1] -> nlist[0]) back to the box
    x1p = xpoly[1]
    x2p = xpoly[0]
    if x2p < x1p:
        xe, ye = _extend(nlist[1], nlist[0], xmin)
    else:
        xe, ye = _extend(nlist[1], nlist[0], xmax)
    n1 = _nearest_node(grid, xe, ye)

    # extend the last segment (nlist[-2] -> nlist[-1])
    x1p = xpoly[-2]
    x2p = xpoly[-1]
    if x2p < x1p:
        xe, ye = _extend(nlist[-2], nlist[-1], xmin)
    else:
        xe, ye = _extend(nlist[-2], nlist[-1], xmax)
    n2 = _nearest_node(grid, xe, ye)

    # close the polygon along the outer boundary from n2 to n1
    obn = list(grid.obn[1:]) if grid.obn and grid.obn[0] == 0 else \
        list(grid.obn)
    # the Fortran obn(0:onbn) wraps: find n2, walk to n1
    try:
        i2 = obn.index(n2)
    except ValueError:
        i2 = -1
    if i2 >= 0:
        idx = i2                       # append n2 itself first
        count = 0
        while count < len(obn):
            xpoly.append(grid.x[obn[idx] - 1])
            ypoly.append(grid.y[obn[idx] - 1])
            if obn[idx] == n1:
                break
            idx = (idx + 1) % len(obn)
            count += 1

    # ---- choose elements whose centroid is inside the polygon -------
    chosen = []
    for i in range(1, grid.ne + 1):
        xc, yc = element_centroid(grid, i)
        if geometry.point_in_polygon(xc, yc, xpoly, ypoly):
            chosen.append(i)
    if not chosen:
        raise ValueError("No elements found inside the split polygon")

    # ---- duplicate each wall node; redirect chosen elements ---------
    nn = grid.nn
    new_count = 0
    # nodes along the *original* wall (the Fortran duplicates all of
    # nlist(1..nnlist))
    wall_nodes = list(nlist)
    chset = set(chosen)
    for n in wall_nodes:
        nn += 1
        grid.add_node(grid.x[n - 1], grid.y[n - 1])
        new_count += 1
        for li in range(1, grid.ne + 1):
            if li in chset:
                row = grid.in_[li - 1]
                for k in range(3):
                    if row[k] == n:
                        row[k] = nn
    progress(100, f"Split mesh along {len(wall)} segments: created "
                  f"{new_count} duplicate node(s)")
    return new_count


def cseg_length(grid: Grid) -> Tuple[float, int]:
    """Total length and count of the chosen segments
    (``cseg_length``, segs.f90:582).

    Sums the Euclidean length of every segment that has the CHOSEN bit
    set in ``grid.seg_flag`` (aligned with ``grid.edge_segments()``;
    a missing/short ``seg_flag`` is treated as all-unchosen).

    Returns ``(sum_length, nch_seg)``.
    """
    segs = grid.edge_segments()
    if len(grid.seg_flag) != len(segs):
        return 0.0, 0
    bit = 1 << iofmt.CHOSEN
    total = 0.0
    n = 0
    for (n1, n2, _e1, _e2), f in zip(segs, grid.seg_flag):
        if f & bit:
            xl = grid.x[n1 - 1] - grid.x[n2 - 1]
            yl = grid.y[n1 - 1] - grid.y[n2 - 1]
            total += math.sqrt(xl * xl + yl * yl)
            n += 1
    return total, n


def seg_path(grid: Grid, node1: int, node2: int,
             toggle: bool = True,
             progress=None) -> List[int]:
    """Greedy nearest-path along element edges from ``node1`` to
    ``node2``, toggling each segment's CHOSEN flag.

    Port of ``tog_s_line`` (segs.f90:514) minus the mouse picking: the
    user supplies the two endpoint nodes directly.  Starting at node1,
    repeatedly step to the neighbour (in the element-edge graph) that
    is closest to node2; the traversed segment's chosen bit is toggled
    in ``grid.seg_flag`` (created on demand, aligned with
    ``grid.edge_segments()``).  Stops when node2 is reached.

    Returns the ordered node path (node1 first, node2 last).
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    conn = node_connections(grid)
    nn = grid.nn
    if not (1 <= node1 <= nn and 1 <= node2 <= nn):
        raise ValueError("seg_path: endpoint node out of range")
    segs = grid.edge_segments()
    # find segment index for a node pair (unordered)
    seg_index = {}
    for i, (q, r, _e1, _e2) in enumerate(segs):
        seg_index[(min(q, r), max(q, r))] = i
    if len(grid.seg_flag) != len(segs):
        grid.seg_flag = [0] * len(segs)
    bit = 1 << iofmt.CHOSEN

    path = [node1]
    cur = node1
    x2, y2 = grid.x[node2 - 1], grid.y[node2 - 1]
    guard = 0
    while cur != node2:
        best = None
        best_d = 1.0e20
        for nb in conn[cur - 1]:
            d = math.hypot(grid.x[nb - 1] - x2, grid.y[nb - 1] - y2)
            if d < best_d:
                best, best_d = nb, d
        if best is None:
            break
        key = (min(cur, best), max(cur, best))
        if key in seg_index:
            if toggle:
                grid.seg_flag[seg_index[key]] ^= bit
            else:
                grid.seg_flag[seg_index[key]] |= bit
        cur = best
        path.append(cur)
        guard += 1
        if guard > nn:
            break
    return path


def make_bnd_segs(grid: Grid) -> None:
    """Form ordered sets of boundary segments for each area
    (``make_bnd_segs``, segs.f90:1363).

    For each area ``i`` the boundary node list ``bn(i)`` is walked;
    every consecutive node pair ``(n1, n2)`` is looked up in the
    segment list and the 1-based segment number is appended to
    ``grid.bs[i-1]``.  Each found segment's ANY_BNDY flag is set in
    ``grid.seg_flag``.

    Mirrors the Fortran exactly: pairs are matched in either
    orientation (``n1==seg_node(j,2).and.n2==seg_node(j,1)`` or
    ``n1==seg_node(j,1).and.n2==seg_node(j,2)``) and the first matching
    segment wins.  A pair that is not a mesh edge is silently skipped
    (the Fortran leaves ``found`` false and moves on).

    The segment numbering follows ``grid.edge_segments()`` (1-based),
    the same ordering used by ``cseg_length``/``seg_path`` for
    ``grid.seg_flag``.
    """
    segs = grid.edge_segments()
    nseg = len(segs)
    # first occurrence wins: mirrors the Fortran linear scan + exit
    seg_index: Dict[Tuple[int, int], int] = {}
    for j, (q, r, _e1, _e2) in enumerate(segs, start=1):
        key = (q, r) if q < r else (r, q)
        if key not in seg_index:
            seg_index[key] = j
    # keep seg_flag aligned with the segment list
    if len(grid.seg_flag) != nseg:
        grid.seg_flag = [0] * nseg
    bndy_bit = 1 << iofmt.ANY_BNDY
    # ensure bs has one (possibly empty) list per area
    while len(grid.bs) < grid.area:
        grid.bs.append([])
    for a in range(1, grid.area + 1):
        per_area = []
        bn = grid.bn[a - 1]
        # bn follows the wrap convention bn[0] == bn[-1]
        for k in range(len(bn) - 1):
            n1, n2 = bn[k], bn[k + 1]
            if n1 == 0 or n2 == 0:
                continue
            key = (n1, n2) if n1 < n2 else (n2, n1)
            j = seg_index.get(key)
            if j is not None:
                per_area.append(j)
                grid.seg_flag[j - 1] |= bndy_bit
        grid.bs[a - 1] = per_area


def read_raw_ascii_nprop(grid: Grid, path: str = "raw_ascii_nprop.dat"
                         ) -> None:
    """Read raw ascii NPROP (``read_raw_ascii_nprop``, nd.f90).

    Overwrites the current nodal property data with the values in the
    file (plain list-directed ``nprop(i), i=1,nn``)."""
    with open(path) as f:
        toks = []
        while len(toks) < grid.nn:
            line = f.readline()
            if not line:
                break
            toks.extend(line.split())
    if len(toks) < grid.nn:
        raise ValueError(f"{path}: expected {grid.nn} values, "
                         f"found {len(toks)}")
    grid.nprop = [float(t) for t in toks[:grid.nn]]


def read_raw_ascii_eprop(grid: Grid, path: str = "raw_ascii_eprop.dat"
                         ) -> None:
    """Read raw ascii EPROP (``read_raw_ascii_eprop``, el.f90).

    Overwrites the current element property data with the values in the
    file (plain list-directed ``eprop(i), i=1,ne``)."""
    with open(path) as f:
        toks = []
        while len(toks) < grid.ne:
            line = f.readline()
            if not line:
                break
            toks.extend(line.split())
    if len(toks) < grid.ne:
        raise ValueError(f"{path}: expected {grid.ne} values, "
                         f"found {len(toks)}")
    grid.eprop = [float(t) for t in toks[:grid.ne]]


# ======================================================================
# node / area information (nd.f90 show_node_*, gen.f90 show_area_*)
# ======================================================================
def node_info(grid: Grid, node: int) -> dict:
    """Return a dictionary of information about one node.

    Mirrors the window shown by ``show_node_mouse`` /
    ``show_node_keyboard`` (nd.f90:2422)::

        NODE number
        X coord, Y coord
        Property (nprop value, if allocated)
        Boundary node flag (any boundary)
        number of connecting nodes
    """
    if not (1 <= node <= grid.nn):
        raise ValueError(f"node {node} out of range")
    conn = node_connections(grid)
    return {
        "node": node,
        "x": grid.x[node - 1],
        "y": grid.y[node - 1],
        "property": (grid.nprop[node - 1] if node <= len(grid.nprop)
                     else None),
        "boundary": is_boundary_node(grid, node),
        "nconnections": len(conn[node - 1]) if node - 1 < len(conn) else 0,
    }


def area_info(grid: Grid, area: int) -> dict:
    """Return a dictionary of information about one area.

    Mirrors ``show_area_mouse`` (nd.f90:2466)::

        AREA number
        Target length (elength)
        Stretch factor
        Node drop rate
        number of boundary nodes
    """
    if not (1 <= area <= grid.area):
        raise ValueError(f"area {area} out of range")
    bn = grid.bn[area - 1]
    return {
        "area": area,
        "elength": grid.elength[area - 1],
        "y_elength": grid.y_elength[area - 1],
        "stretch_factor": grid.stretch_factor[area - 1],
        "ndrop_rate": grid.ndrop_rate[area - 1],
        "hole": grid.hole[area - 1],
        "nbn": (len(bn) - 1) if bn and bn[0] == bn[-1] else len(bn),
    }


def grid_statistics(grid: Grid, field_data=None) -> dict:
    """Return the Grid-statistics information block.

    Port of ``grid_statistics`` (gridbldr.f90:451): current values of
    nodes, bandwidth, elements, node connections, grid areas, colour
    fills, outer boundary nodes, field data points and segments.

    ``field_data`` may be a :class:`FieldData` set (its point count is
    reported like the Fortran ``ndata``).
    """
    conn = node_connections(grid)
    mnicon = 0
    nd_at = 0
    for i, c in enumerate(conn, start=1):
        if len(c) > mnicon:
            mnicon = len(c)
            nd_at = i
    return {
        "nodes": grid.nn,
        "elements": grid.ne,
        "bandwidth": bandwidth(grid),
        "max_node_connections": mnicon,
        "node_at_max_connections": nd_at,
        "grid_areas": grid.area,
        "outer_boundary_nodes": (len(grid.obn) - 1) if grid.obn else 0,
        "field_data_points": (field_data.npoints if field_data is not None
                              else 0),
        "segments": len(grid.calc_segments()),
    }


def pt2pt_distance(x1: float, y1: float, x2: float, y2: float) -> float:
    """Distance between two points (Tool menu Distance; new.f90:185)."""
    return math.hypot(x2 - x1, y2 - y1)


# ======================================================================
# Edit/Node/Xtras: overlay / boundary -> TECPLOT from nprop
# (nd.f90 nprop2ovr2tecplot / nprop2bnd2tecplot)
# ======================================================================
def find_element(grid: Grid, x: float, y: float,
                 eps: float = 0.0) -> int:
    """Return the element containing (x, y), or -1 if none.

    Port of ``find_element`` (el.f90:2454): for each element the three
    edge cross-products must all be > 0 (a point strictly inside the
    triangle).
    """
    for i in range(1, grid.ne + 1):
        a, b, c = grid.in_[i - 1]
        ax, ay = grid.x[a - 1], grid.y[a - 1]
        bx, by = grid.x[b - 1], grid.y[b - 1]
        cx, cy = grid.x[c - 1], grid.y[c - 1]
        f1 = (y - ay) * (bx - ax) - (x - ax) * (by - ay)
        if f1 <= eps:
            continue
        f2 = (y - by) * (cx - bx) - (x - bx) * (cy - by)
        if f2 <= eps:
            continue
        f3 = (y - cy) * (ax - cx) - (x - cx) * (ay - cy)
        if f3 <= eps:
            continue
        return i
    return -1


def tri_interp(x1, y1, p1, x2, y2, p2, x3, y3, p3, xint, yint) -> float:
    """Linear interpolation of a function on a triangle at (xint, yint).

    Port of ``tri_interp`` (nd.f90:1331) using barycentric weights.
    """
    area = ((y2 - y3) * x1 + (y3 - y1) * x2 + (y1 - y2) * x3) / 2.0
    if abs(area) < 1e-30:
        return (p1 + p2 + p3) / 3.0
    w1 = ((x2 * y3 - x3 * y2) + (y2 - y3) * xint
          + (x3 - x2) * yint) / (2.0 * area)
    w2 = ((x3 * y1 - x1 * y3) + (y3 - y1) * xint
          + (x1 - x3) * yint) / (2.0 * area)
    w3 = ((x1 * y2 - x2 * y1) + (y1 - y2) * xint
          + (x2 - x1) * yint) / (2.0 * area)
    return w1 * p1 + w2 * p2 + w3 * p3


def nprop2ovr2tecplot(grid: Grid, overlay, prefix: str,
                      path: Optional[str] = None) -> str:
    """Interpolate nprop z values onto an overlay and write Tecplot.

    Port of ``nprop2ovr2tecplot`` (nd.f90:1269): for each overlay
    point a z-coordinate is interpolated from the current nodal
    property (``tri_interp`` inside the containing element, otherwise
    the nearest node's value) and every overlay polyline is written as
    a ``GEOMETRY T=LINE3D`` block.

    The output file is ``<overlay name>.tec_geometry.dat`` (the
    original writes ``cur_ovr_file(:len)//'.tec_geometry.dat'``).
    """
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    if path is None:
        path = (overlay.name if overlay.name else "overlay") + \
            ".tec_geometry.dat"
    lines: List[str] = []
    for lst in overlay.lists:
        pts = []
        for x, y in lst:
            l = find_element(grid, x, y)
            if l > 0:
                a, b, c = grid.in_[l - 1]
                z = tri_interp(grid.x[a - 1], grid.y[a - 1],
                               grid.nprop[a - 1],
                               grid.x[b - 1], grid.y[b - 1],
                               grid.nprop[b - 1],
                               grid.x[c - 1], grid.y[c - 1],
                               grid.nprop[c - 1], x, y)
            else:
                nde = _nearest_node(grid, x, y)
                z = grid.nprop[nde - 1]
            pts.append((x, y, z))
        if pts:
            lines.append("GEOMETRY T=LINE3D")
            lines.append("1")
            lines.append(str(len(pts)))
            lines.extend(f"{x:.12g} {y:.12g} {z:.12g}"
                         for x, y, z in pts)
    with open(path, "w") as f:
        f.write("\n".join(lines) + "\n")
    return path


def nprop2bnd2tecplot(grid: Grid, prefix: str,
                      path: Optional[str] = None) -> str:
    """Interpolate nprop z values onto every area boundary and write
    Tecplot (``nprop2bnd2tecplot``, nd.f90:1236).

    The output file is ``<prefix>.bnd.tec_geometry.dat``.  Each area
    boundary becomes one ``GEOMETRY T=LINE3D`` block.
    """
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    if path is None:
        path = prefix + ".bnd.tec_geometry.dat"
    lines: List[str] = []
    for a in range(1, grid.area + 1):
        bn = grid.bn[a - 1]
        pts = [(grid.x[n - 1], grid.y[n - 1],
                grid.nprop[n - 1] if n <= grid.nn else 0.0)
               for n in bn]
        if pts:
            lines.append("GEOMETRY T=LINE3D")
            lines.append("1")
            lines.append(str(len(pts)))
            lines.extend(f"{x:.12g} {y:.12g} {z:.12g}"
                         for x, y, z in pts)
    with open(path, "w") as f:
        f.write("\n".join(lines) + "\n")
    return path


def _nearest_node(grid: Grid, x: float, y: float) -> int:
    best = 1
    best_d = float("inf")
    for i in range(grid.nn):
        d = math.hypot(x - grid.x[i], y - grid.y[i])
        if d < best_d:
            best_d = d
            best = i + 1
    return best


# ======================================================================
# Edit/Mesh: area numbers from .GEN (mesh.f90 area_num_from_gendat)
# ======================================================================
def element_centroid(grid: Grid, e: int) -> Tuple[float, float]:
    """Centroid of element ``e`` (1-based)."""
    a, b, c = grid.in_[e - 1]
    return ((grid.x[a - 1] + grid.x[b - 1] + grid.x[c - 1]) / 3.0,
            (grid.y[a - 1] + grid.y[b - 1] + grid.y[c - 1]) / 3.0)


def area_number_from_gendat(grid: Grid, gen_path: str) -> None:
    """Re-assign element area numbers from a .GEN file.

    Port of ``area_num_from_gendat`` (mesh.f90): every element whose
    centroid falls inside an area polygon defined by the .GEN file is
    assigned that area number; elements in no area get -999.
    """
    from .iofmt import read_gendat

    source = read_gendat(gen_path)
    # reset all area numbers
    grid.el_area = [-999] * grid.ne
    for a in range(1, source.area + 1):
        px, py = source.area_polygon(a)
        for e in range(1, grid.ne + 1):
            xc, yc = element_centroid(grid, e)
            if geometry.point_in_polygon(xc, yc, px, py):
                grid.el_area[e - 1] = a


# ======================================================================
# Edit/Mesh: Fit in .OVR (mesh.f90 fit_quads_within_ovr)
# ======================================================================
def fit_quads_within_ovr(grid: Grid, overlay, nx: int, ny: int,
                         number_y_first: bool = True,
                         plan_view: bool = True) -> None:
    """Fit the current rectangular mesh into the irregular boundary
    defined by a 4-side .OVR file (Edit/Mesh -> Fit in .OVR).

    Port of ``fit_quads_within_ovr`` (mesh.f90).  The .OVR file must
    contain four polylines (the four sides of the domain) entered in
    counter-clockwise order sharing end points.

    ``nx``/``ny`` are the numbers of nodes in the X and Y directions of
    the rectangular mesh; ``number_y_first`` is the numbering scheme
    used to build it (see :func:`rectangular_grid`).
    """
    if len(overlay.lists) < 4:
        raise ValueError("Fit in .OVR requires 4 side polylines")
    # Flatten the overlay points exactly as the Fortran xo()/yo() arrays
    # are built (read_overlay, ovr.f90): xo(1) holds the sentinel
    # (xstop, ystop, normally -999 -999).  Every subsequent coordinate
    # pair read from the file -- including the -999 -999 markers that
    # terminate each polyline -- is appended.  Python's ``Overlay``
    # strips those markers into ``lists``, so we re-insert one between
    # every pair of lists (and after the last) to reproduce the flat
    # stream the Fortran walks.
    xstop = overlay.xstop if abs(overlay.xstop) > 1.0e-5 else -999.0
    ystop = overlay.ystop if abs(overlay.ystop) > 1.0e-5 else -999.0
    xo: List[float] = [xstop]
    yo: List[float] = [ystop]
    for lst in overlay.lists:
        for x, y in lst:
            xo.append(x)
            yo.append(y)
        xo.append(xstop)
        yo.append(ystop)

    # A coordinate pair equal to the sentinel terminates a side.  This
    # is exactly the Fortran ``while abs(xo(i)-xo(1)).gt.1.e-5`` test.

    # temporarily held coords
    x_tmp = grid.x[:]
    y_tmp = grid.y[:]

    # mesh numbering scheme
    if number_y_first:
        n1, n2, n3, n4 = 1, (nx - 1) * ny + 1, grid.nn, ny
        ix, iy = ny, 1
    else:
        n1, n2, n3, n4 = 1, nx, grid.nn, (ny - 1) * nx + 1
        ix, iy = 1, ny

    def _side_length(path) -> float:
        total = 0.0
        for k in range(1, len(path)):
            total += math.hypot(path[k][0] - path[k - 1][0],
                                path[k][1] - path[k - 1][1])
        return total

    def _rmu(path) -> List[float]:
        """Cumulative arc-length fractions along ``path`` (0..1)."""
        r: List[float] = []
        total = _side_length(path)
        acc = 0.0
        for k, pt in enumerate(path):
            if k > 0:
                acc += math.hypot(pt[0] - path[k - 1][0],
                                  pt[1] - path[k - 1][1])
            r.append(acc / total if total > 0 else 0.0)
        return r

    # read the overlay point stream one side at a time
    def next_side(i: int):
        """Return (list-of-points, index-after-the-side) starting at
        stream position ``i`` (which is a valid coordinate)."""
        pts = []
        while i < len(xo):
            if abs(xo[i] - xstop) <= 1.0e-5:
                break
            pts.append((xo[i], yo[i]))
            i += 1
        return pts, i

    def map_side(side, rmu_ovr, r, j):
        """Place grid node ``j`` at the arc-length fraction ``r`` along
        ``side`` (a reversed fraction ``rev`` handled by the caller)."""
        for k in range(len(rmu_ovr) - 1):
            if rmu_ovr[k] <= r <= rmu_ovr[k + 1]:
                den = rmu_ovr[k + 1] - rmu_ovr[k]
                f = (r - rmu_ovr[k]) / den if den > 1e-30 else 0.0
                x_tmp[j - 1] = (side[k][0]
                                + f * (side[k + 1][0] - side[k][0]))
                y_tmp[j - 1] = (side[k][1]
                                + f * (side[k + 1][1] - side[k][1]))
                return
        # fraction falls outside the side (round-off): clamp
        x_tmp[j - 1] = side[-1][0]
        y_tmp[j - 1] = side[-1][1]

    def grid_rmu(start, stop, step):
        """(node numbers, cumulative-length fractions) of the grid
        boundary string starting at ``start`` and stepping ``step``."""
        nodes = list(range(start, stop, step))
        acc = [0.0]
        for a, b in zip(nodes[:-1], nodes[1:]):
            acc.append(acc[-1] + math.hypot(
                grid.x[b - 1] - grid.x[a - 1],
                grid.y[b - 1] - grid.y[a - 1]))
        total = acc[-1] or 1.0
        return nodes, [v / total for v in acc]

    # side 1: nodes n1 .. n2 spaced every ``ix`` along the grid
    #         boundary; the grid side length is accumulated over the
    #         node string and nodes are placed at the same cumulated
    #         fractions along the .ovr side.
    side, i = next_side(2)
    if not side:
        return
    rmu_ovr = _rmu(side)
    gnodes1, rmu_gx = grid_rmu(n1, n2 + 1, ix)   # length nx
    # The first .ovr point of each side defines its corner node
    x_tmp[n1 - 1] = side[0][0]
    y_tmp[n1 - 1] = side[0][1]
    for p in range(1, len(gnodes1)):             # interior nodes + n2
        map_side(side, rmu_ovr, rmu_gx[p], gnodes1[p])

    # side 2: nodes n2 .. n3 every ``iy``
    side, i = next_side(i + 1)
    if not side:
        return
    rmu_ovr = _rmu(side)
    gnodes2, rmu_gy = grid_rmu(n2, n3 + 1, iy)   # length ny
    x_tmp[n2 - 1] = side[0][0]
    y_tmp[n2 - 1] = side[0][1]
    for p in range(1, len(gnodes2)):
        map_side(side, rmu_ovr, rmu_gy[p], gnodes2[p])

    # side 3: nodes n3 .. n4 every ``-ix``.  The Fortran reuses the
    # side-1 rmu_gx values reversed (jj = nx-1..1, r = 1-rmu_gx(jj));
    # n3 is placed at side[0] explicitly and the loop covers
    # n3-ix .. n4.
    side, i = next_side(i + 1)
    if not side:
        return
    rmu_ovr = _rmu(side)
    x_tmp[n3 - 1] = side[0][0]
    y_tmp[n3 - 1] = side[0][1]
    j = n3 - ix
    for pos in range(1, nx):
        r = 1.0 - rmu_gx[nx - 1 - pos]
        map_side(side, rmu_ovr, r, j)
        j -= ix
        if j < n4:
            break

    # side 4: nodes n4 .. n1 every ``-iy`` (reuses rmu_gy reversed).
    side, i = next_side(i + 1)
    if not side:
        return
    rmu_ovr = _rmu(side)
    x_tmp[n4 - 1] = side[0][0]
    y_tmp[n4 - 1] = side[0][1]
    j = n4 - iy
    for pos in range(1, ny):
        r = 1.0 - rmu_gy[ny - 1 - pos]
        map_side(side, rmu_ovr, r, j)
        j -= iy
        if j < n1:
            break

    grid.x = x_tmp
    grid.y = y_tmp
