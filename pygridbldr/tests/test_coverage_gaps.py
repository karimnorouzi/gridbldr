"""Tests for the Fortran-coverage gap fixes:

- ``node_connections_from_quads`` (basin.f90) in core.connections
- ``remove_plateaus``            (basin.f90) in core.basin
- ``expand_n_chosen`` / ``expand_e_chosen`` (nd.f90 / el.f90) in
  core.editing
- chosen-segment ``.sch`` file I/O (segs.f90) in core.ascii_io
- ``set_bnode_types`` (nd.f90) in core.bc
- ``combine_els`` (del.f90) in core.editing
"""
import os
import math

import pytest

from gridbldr.core.grid import Grid, AreaProperties
from gridbldr.core.generator import generate
from gridbldr.core import (connections, basin, editing, ascii_io, iofmt,
                           bc)

from conftest import build_square


def _filled(elength=400.0):
    g = build_square(elength=elength)
    generate(g, engine="advancing_front", progress=lambda p, m: None)
    return g


def _quad_grid(nx=3, ny=3):
    """A rectangular (quad-based) grid whose element table stores each
    quad as two triangles, like a GRID BUILDER ``rect_mesh``."""
    g = Grid()
    nodes = {}
    for j in range(ny + 1):
        for i in range(nx + 1):
            nodes[(i, j)] = g.add_node(10.0 * i, 10.0 * j)
    for j in range(ny):
        for i in range(nx):
            n1 = nodes[(i, j)]
            n2 = nodes[(i + 1, j)]
            n3 = nodes[(i + 1, j + 1)]
            n4 = nodes[(i, j + 1)]
            # split quad (n1,n2,n3,n4) along diagonal n1-n3
            g.add_element(n1, n2, n3)
            g.add_element(n1, n3, n4)
    outer = [nodes[(i, 0)] for i in range(nx + 1)] + \
        [nodes[(nx, j)] for j in range(1, ny + 1)] + \
        [nodes[(i, ny)] for i in range(nx - 1, -1, -1)] + \
        [nodes[(0, j)] for j in range(ny - 1, 0, -1)]
    g.set_outer_boundary(outer)
    g.set_area_boundary(1, outer)
    g.set_area_props(1, AreaProperties(elength=10.0))
    return g


# ----------------------------------------------------------------------
# node_connections_from_quads
# ----------------------------------------------------------------------
class TestNodeConnectionsFromQuads:
    def test_single_quad_all_connected(self):
        g = Grid()
        n1 = g.add_node(0, 0)
        n2 = g.add_node(1, 0)
        n3 = g.add_node(1, 1)
        n4 = g.add_node(0, 1)
        g.add_element(n1, n2, n3)
        g.add_element(n1, n3, n4)
        g.set_outer_boundary([n1, n2, n3, n4])
        conn = connections.node_connections_from_quads(g)
        assert len(conn) == 4
        # each corner connects to the other three corners
        for row, self_n in zip(conn, (n1, n2, n3, n4)):
            assert len(row) == 3
            assert set(row) == {n1, n2, n3, n4} - {self_n}

    def test_rect_grid_corner_degree(self):
        g = _quad_grid(3, 3)
        conn = connections.node_connections_from_quads(g)
        # corner node 1 (0,0) connects to its 3 quad partners only
        assert len(conn[0]) == 3
        # interior node (10,10) - node id 6 (col1,row1)
        #   3x3 quads of two triangles each: ne=18 nodes=16
        #   (0,0)=1 (1,0)=2 (2,0)=3 (3,0)=4
        #   (0,1)=5 (1,1)=6 (2,1)=7 (3,1)=8 ...
        # The quad graph connects all six pairs (including the diagonal)
        # so an interior node of a structured grid touches all 8
        # surrounding nodes (X-pattern), exactly like the Fortran.
        assert len(conn[5]) == 8

    def test_boundary_node_ordered_ccw(self):
        g = _quad_grid(2, 2)
        conn = connections.node_connections_from_quads(g)
        # node (0,0) is corner: exactly 3 neighbours.  The ordering must
        # be counter-clockwise: (1,0) then (1,1) then (0,1) i.e. id
        # order 2, 5, 4.
        row = conn[0]
        assert row[0] == 2       # downstream outer boundary start
        # CCW ordering: angles strictly increase
        cx, cy = g.x[0], g.y[0]
        angs = []
        for nb in row:
            angs.append(math.degrees(math.atan2(g.y[nb - 1] - cy,
                                                g.x[nb - 1] - cx)) % 360)
        diffs = [(angs[i + 1] - angs[i]) % 360 for i in range(len(angs) - 1)]
        assert all(0 < d < 180 for d in diffs)


# ----------------------------------------------------------------------
# remove_plateaus
# ----------------------------------------------------------------------
class TestRemovePlateaus:
    def test_flat_plateau_breaks(self):
        g = _filled()
        g.nprop = [5.0] * g.nn          # a completely flat surface
        before = list(g.nprop)
        n = basin.remove_plateaus(g)
        assert n > 0
        # every touched node dropped slightly
        changed = sum(1 for a, b in zip(before, g.nprop) if a != b)
        assert changed == n

    def test_chosen_outlet_protected(self):
        g = _filled()
        g.nprop = [5.0] * g.nn
        # choose the center node (least distant from centroid)
        cx = (g.xmin + g.xmax) / 2.0
        cy = (g.ymin + g.ymax) / 2.0
        center = min(range(1, g.nn + 1),
                     key=lambda i: math.hypot(g.x[i - 1] - cx,
                                              g.y[i - 1] - cy))
        before = g.nprop[center - 1]
        basin.remove_plateaus(g, chosen=[center])
        assert g.nprop[center - 1] == before

    def test_nonflat_surface_untouched(self):
        g = _filled()
        # strictly monotonic unique values: no node equals a neighbour
        g.nprop = [float(i + 1) for i in range(g.nn)]
        before = list(g.nprop)
        basin.remove_plateaus(g)
        assert g.nprop == before

    def test_quad_mesh_flag(self):
        g = _quad_grid(3, 3)
        g.nprop = [3.0] * g.nn
        n = basin.remove_plateaus(g, quad_mesh=True)
        assert n > 0


# ----------------------------------------------------------------------
# expand chosen
# ----------------------------------------------------------------------
class TestExpandChosen:
    def test_expand_n_chosen_clusters(self):
        g = _filled()
        # choose one node of one element
        a, b, c = g.in_[0]
        g.node_flag = [0] * g.nn
        g.node_flag[a - 1] = 1 << iofmt.CHOSEN
        added = editing.expand_n_chosen(g)
        assert added >= 2
        # all three corners of that element now chosen
        for n in (a, b, c):
            assert g.node_flag[n - 1] & (1 << iofmt.CHOSEN)

    def test_expand_e_chosen(self):
        g = _filled()
        g.elem_flag = [0] * g.ne
        g.node_flag = [0] * g.nn
        a, b, c = g.in_[0]
        g.node_flag[a - 1] = 1 << iofmt.CHOSEN
        added = editing.expand_e_chosen(g)
        assert added >= 1
        # the first element now chosen
        assert g.elem_flag[0] & (1 << iofmt.CHOSEN)


# ----------------------------------------------------------------------
# chosen-segment .sch I/O
# ----------------------------------------------------------------------
class TestChosenSegmentIo:
    def _marked(self):
        g = _filled()
        segs = g.edge_segments()
        g.seg_flag = [0] * len(segs)
        for i in range(0, len(segs), 5):
            g.seg_flag[i] = 1 << iofmt.CHOSEN
        return g

    def test_ascii_roundtrip(self, tmp_path):
        g = self._marked()
        p = str(tmp_path / "my.sch")
        ascii_io.save_sch_ascii(g, p, name="set A")
        g2 = _filled()
        name = ascii_io.read_sch_ascii(g2, p)
        assert name == "set A"
        segs = g.edge_segments()
        assert len(g2.seg_flag) == len(segs)
        for i in range(len(segs)):
            a = bool(g.seg_flag[i] & (1 << iofmt.CHOSEN))
            b = bool(g2.seg_flag[i] & (1 << iofmt.CHOSEN))
            assert a == b

    def test_binary_roundtrip(self, tmp_path):
        g = self._marked()
        p = str(tmp_path / "my.schb")
        ascii_io.save_sch_binary(g, p, name="set B")
        g2 = _filled()
        name = ascii_io.read_sch_binary(g2, p)
        assert name == "set B"
        segs = g.edge_segments()
        for i in range(len(segs)):
            a = bool(g.seg_flag[i] & (1 << iofmt.CHOSEN))
            b = bool(g2.seg_flag[i] & (1 << iofmt.CHOSEN))
            assert a == b

    def test_toggle_ascii(self, tmp_path):
        g = self._marked()
        p = str(tmp_path / "my.sch")
        ascii_io.save_sch_ascii(g, p)
        g2 = _filled()
        g2.seg_flag = [1 << iofmt.CHOSEN] * len(g2.edge_segments())
        ascii_io.read_sch_ascii(g2, p, toggle=True)
        # all-on XOR all-original => complement of original
        for i in range(len(g.edge_segments())):
            orig = bool(g.seg_flag[i] & (1 << iofmt.CHOSEN))
            got = bool(g2.seg_flag[i] & (1 << iofmt.CHOSEN))
            assert got == (not orig)


# ----------------------------------------------------------------------
# set_bnode_types  (nd.f90)
# ----------------------------------------------------------------------
class TestSetBnodeTypes:
    def test_all_second_type_and_zero_flux(self):
        g = _filled()
        g.node_flag = [0] * g.nn
        g.bc_2 = [99.0] * g.nn
        bc.set_bnode_types(g)
        for i in range(g.nn):
            assert g.node_flag[i] & (1 << iofmt.B_2ND_TYPE)
            assert g.bc_2[i] == 0.0

    def test_outer_boundary_flags(self):
        g = _filled()
        g.node_flag = [0] * g.nn
        bc.set_bnode_types(g)
        obn = g.obn[1:]
        for n in obn:
            f = g.node_flag[n - 1]
            assert f & (1 << 10)      # out_bndy
            assert f & (1 << 11)      # any_bndy
        # an interior node has neither boundary flag
        interior = [i for i in range(1, g.nn + 1) if i not in obn]
        assert interior
        for n in interior:
            f = g.node_flag[n - 1]
            assert not (f & (1 << 10))
            assert not (f & (1 << 11))

    def test_hole_area_out_bndy(self):
        from conftest import build_hole
        g = build_hole()
        g.node_flag = [0] * g.nn
        bc.set_bnode_types(g)
        # hole boundary nodes get out_bndy too
        for n in g.bn[1][:-1]:
            assert g.node_flag[n - 1] & (1 << 10)


# ----------------------------------------------------------------------
# combine_els  (del.f90)
# ----------------------------------------------------------------------
class TestCombineEls:
    def test_two_triangles_merge(self):
        g = Grid()
        n1 = g.add_node(0, 0)
        n2 = g.add_node(1, 0)
        n3 = g.add_node(1, 1)
        n4 = g.add_node(0, 1)
        e1 = g.add_element(n1, n2, n3)
        e2 = g.add_element(n1, n3, n4)
        # combine at node n1: l1 = (n1,n2,n3), l2 = (n1,n3,n4) so the
        # common "downstream" neighbour of n1 in l1 is ndl = n3.
        res = editing.combine_els(g, n1, e1, e2)
        assert sorted(res) == sorted((n2, n3, n4))
        # the combined triangle lives in element l1
        assert sorted(g.in_[0]) == sorted((n2, n3, n4))

    def test_reverse_orientation(self):
        g = Grid()
        n1 = g.add_node(0, 0)
        n2 = g.add_node(1, 0)
        n3 = g.add_node(1, 1)
        n4 = g.add_node(0, 1)
        e1 = g.add_element(n1, n2, n3)
        e2 = g.add_element(n1, n3, n4)
        # combine at node n3 - the two triangles are on the other side
        res = editing.combine_els(g, n3, e1, e2)
        assert sorted(res) == sorted((n1, n2, n4))
        assert sorted(g.in_[0]) == sorted((n1, n2, n4))


def test_cseg_length():
    """editing.cseg_length: chosen-segment total length (segs.f90)."""
    from gridbldr.core import editing
    from gridbldr.core import iofmt
    g = _quad_grid(3, 2)          # 3x2 cell rectangular grid, dx=dy=10
    segs = g.edge_segments()
    n = len(segs)
    g.seg_flag = [0] * n
    bit = 1 << iofmt.CHOSEN
    # choose the two bottom horizontal edges (10 units each)
    # node 1 = (0,0), node 2 = (10,0), node 3 = (20,0)
    for i, (q, r, _e1, _e2) in enumerate(segs):
        if {q, r} == {1, 2} or {q, r} == {2, 3}:
            g.seg_flag[i] |= bit
    total, cnt = editing.cseg_length(g)
    assert cnt == 2
    assert total == 20.0
    # missing seg_flag -> (0.0, 0)
    g.seg_flag = []
    assert editing.cseg_length(g) == (0.0, 0)


def test_refine_boundary():
    """generator.refine_boundary: subdivide chosen boundary segments."""
    from gridbldr.core import generator, iofmt
    g = _quad_grid(2, 1)          # 3x2 cell rectangular, dx=10
    # choose the two bottom boundary nodes (node 1 = (0,0), node 2 = (10,0))
    # node 3 is the third bottom node -- choose the whole bottom edge,
    # i.e. segment (1,2): d = 10, elength=10 -> nels=1 -> no new nodes.
    # Use a smaller elength to force subdivision:
    g.node_flag[0] |= 1 << iofmt.CHOSEN
    g.node_flag[1] |= 1 << iofmt.CHOSEN
    nn_before = g.nn
    n = generator.refine_boundary(g, elength=3.0)   # 10/3 -> nels=3 -> 2 new
    assert n == 2
    assert g.nn == nn_before + 2
    # the two new nodes are between node 1 and 2 on the outer boundary
    ob = g.obn
    assert 1 in ob and 2 in ob
    # check they were spliced in order between 1 and 2
    seq = [ob[i] for i in range(len(ob) - 1)]
    i1 = seq.index(1)
    i2 = seq.index(2)
    i2 = i2 if i2 > i1 else i2 + len(seq)
    between = [seq[(i1 + j) % len(seq)] for j in range(1, i2 - i1)]
    assert len(between) == 2
    # new nodes are > nn_before
    assert all(k > nn_before for k in between)
    # equidistant: node 1 (0,0), node 2 (10,0) -> new at 10/3 and 20/3
    coords = sorted((g.x[k - 1], g.y[k - 1]) for k in between)
    assert abs(coords[0][0] - 10.0 / 3.0) < 1e-9
    assert abs(coords[1][0] - 20.0 / 3.0) < 1e-9
    assert abs(coords[0][1]) < 1e-9 and abs(coords[1][1]) < 1e-9
    # choosing no nodes -> no new nodes
    for i in range(g.nn):
        g.node_flag[i] &= ~(1 << iofmt.CHOSEN)
    n2 = generator.refine_boundary(g, elength=1.0)
    assert n2 == 0


def test_refine_boundary_area_list():
    """refine_boundary also splices new nodes into area boundary lists."""
    from gridbldr.core import generator, iofmt
    g = _quad_grid(2, 1)
    g.node_flag[0] |= 1 << iofmt.CHOSEN
    g.node_flag[1] |= 1 << iofmt.CHOSEN
    generator.refine_boundary(g, elength=3.0)   # 2 new nodes
    bn = g.bn[0]
    # the area list should also contain the two new nodes between 1 and 2
    seq = [bn[i] for i in range(len(bn) - 1)]
    i1 = seq.index(1)
    i2 = seq.index(2)
    i2 = i2 if i2 > i1 else i2 + len(seq)
    between = [seq[(i1 + j) % len(seq)] for j in range(1, i2 - i1)]
    assert len(between) == 2
    assert all(k > 6 for k in between)   # nn_before = 6 in 2x1 quad grid


def test_seg_path():
    """editing.seg_path: greedy nearest-path with segment toggling
    (tog_s_line, segs.f90)."""
    from gridbldr.core import editing, iofmt
    g = _quad_grid(3, 2)          # 3x2 cell rectangular, dx=10
    # node 1 = (0,0), node 4 = (0,20)? -- bottom-left and use a node on
    # the opposite side: node 3 = (20,0) bottom-right.
    path = editing.seg_path(g, 1, 3)
    assert path[0] == 1
    assert path[-1] == 3
    # every consecutive pair must be an element edge
    for a, b in zip(path, path[1:]):
        assert {a, b} in [set(p) for p in
                          ((1,2),(2,3),(1,4),(2,5),(3,6),(4,5),(5,6),
                           (4,7),(5,8),(6,9),(7,8),(8,9),(1,5),(2,6),
                           (4,5),(5,6),(4,8),(5,9))]
    # the segments traversed must now be flagged chosen
    bit = 1 << iofmt.CHOSEN
    assert any(f & bit for f in g.seg_flag)
    # toggle=False sets (not flips); run again flips previous ones off
    g2 = _quad_grid(3, 2)
    editing.seg_path(g2, 1, 3, toggle=False)
    assert any(f & bit for f in g2.seg_flag)


def test_make_bnd_segs():
    """editing.make_bnd_segs: ordered per-area boundary segment lists
    (segs.f90:1363)."""
    from gridbldr.core import editing, iofmt
    g = _quad_grid(3, 2)          # 3x2 cell rectangular, dx=10
    editing.make_bnd_segs(g)
    segs = g.edge_segments()
    n = len(segs)
    # area 1 = the outer boundary (a rectangle with 8 sides)
    assert len(g.bs) == 1
    bs = g.bs[0]
    # every boundary segment is a mesh edge whose endpoints lie on the
    # outer boundary
    ob = set(g.obn)
    assert len(bs) == 10         # 3x2 rectangle: 3+2+3+2 boundary edges
    for s in bs:
        assert 1 <= s <= n
        q, r = segs[s - 1][0], segs[s - 1][1]
        assert q in ob and r in ob
    # consecutive bs entries trace the boundary without jumps: each
    # share a node with the next
    for a, b in zip(bs, bs[1:] + bs[:1]):
        sa = set(segs[a - 1][:2])
        sb = set(segs[b - 1][:2])
        assert sa & sb
    # the ANY_BNDY flag is set on exactly the boundary segments
    bndy_bit = 1 << iofmt.ANY_BNDY
    flagged = [i + 1 for i, f in enumerate(g.seg_flag) if f & bndy_bit]
    assert len(flagged) == 10
    assert set(flagged) == set(bs)


def test_make_bnd_segs_multi_area():
    """make_bnd_segs covers every area; interior area picks up only its
    own boundary segments."""
    from gridbldr.core import editing, iofmt
    g = _quad_grid(3, 2)          # 3x2 cell rectangular, dx=10
    # area 2 = the central 1x1 cell (nodes 5,8 at (10,10)/(20,10) plus
    # their upper partners 4?  -- use the 1x2 middle column of cells:
    # nodes 4,5,6 bottom (y=0), 7,8,9 top (y=10)?  For a 3x2 grid the
    # inner column x=10..20, y=10..20 does not exist; make a thin area
    # that is a full slice instead.
    # 2x1 grid: nodes 1..6 -> middle cell (10..20, 0..10):
    g2 = _quad_grid(2, 1)
    # area 2 = the right-hand cell (nodes 2,3,5,6)
    editing.make_bnd_segs(g2)
    assert len(g2.bs) == 1
    # add a second area inside: the single cell 1 (nodes 1,2,4,5)
    g2.set_area_boundary(2, [1, 2, 5, 4])
    editing.make_bnd_segs(g2)
    assert len(g2.bs) == 2
    segs = g2.edge_segments()
    bndy_bit = 1 << iofmt.ANY_BNDY
    # area 1: the outer boundary (8 edges of the 2x1 rectangle)
    for s in g2.bs[0]:
        q, r = segs[s - 1][0], segs[s - 1][1]
        assert {q, r} in ({1, 2}, {2, 3}, {3, 6}, {6, 5}, {5, 4},
                          {4, 1}, {1, 5}, {2, 6})
    # area 2: the left cell (nodes 1,2,5,4) -> 4 edges
    found = set()
    for s in g2.bs[1]:
        q, r = segs[s - 1][0], segs[s - 1][1]
        found.add(frozenset((q, r)))
    assert found == {frozenset((1, 2)), frozenset((2, 5)),
                     frozenset((5, 4)), frozenset((4, 1))}
    # the shared interior edge of both areas: boundary-of-area-1 edges
    # are also boundary-of-area-2 edges
    bndy_bit = 1 << iofmt.ANY_BNDY
    flag_map = {frozenset((q, r)): f for (q, r, _e1, _e2), f
                in zip(segs, g2.seg_flag)}
    # (1,2) is outer boundary and area-2 boundary -> any_bndy set
    assert flag_map[frozenset((1, 2))] & bndy_bit
    # (2,5) is only area-2 boundary -> still any_bndy set
    assert flag_map[frozenset((2, 5))] & bndy_bit
    # every segment that is a boundary of some area is flagged
    all_bndy = set(g2.bs[0]) | set(g2.bs[1])
    flagged = [i + 1 for i, f in enumerate(g2.seg_flag) if f & bndy_bit]
    assert set(flagged) == set(all_bndy)
