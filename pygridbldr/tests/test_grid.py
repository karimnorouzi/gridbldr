"""Tests for the mesh data model (gridbldr.core.grid)."""
import pytest

from gridbldr.core.grid import Grid, AreaProperties, GridGenerationError


class TestGridBasics:
    def test_add_node_returns_1based(self):
        g = Grid()
        n1 = g.add_node(0.0, 0.0)
        n2 = g.add_node(1.0, 2.0)
        assert n1 == 1 and n2 == 2
        assert g.nn == 2
        assert g.x == [0.0, 1.0]
        assert g.y == [0.0, 2.0]

    def test_add_element(self):
        g = Grid()
        for p in [(0, 0), (1, 0), (0, 1)]:
            g.add_node(*p)
        e = g.add_element(1, 2, 3, 1)
        assert e == 1
        assert g.in_ == [[1, 2, 3]]
        assert g.el_area == [1]
        assert g.ne == 1

    def test_bounds(self):
        g = Grid()
        for p in [(0, 0), (10, -5), (-2, 7)]:
            g.add_node(*p)
        assert g.xmin == -2 and g.xmax == 10
        assert g.ymin == -5 and g.ymax == 7


class TestBoundaries:
    def test_set_area_boundary_wraps(self):
        g = Grid()
        for p in [(0, 0), (1, 0), (1, 1), (0, 1)]:
            g.add_node(*p)
        g.set_area_boundary(1, [1, 2, 3, 4])
        # closes the loop: first == last
        assert g.bn[0][0] == g.bn[0][-1]
        assert g.bn[0] == [1, 2, 3, 4, 1]

    def test_set_outer_boundary_wraps(self):
        g = Grid()
        for p in [(0, 0), (1, 0), (0, 1)]:
            g.add_node(*p)
        g.set_outer_boundary([1, 2, 3])
        assert g.obn[0] == g.obn[-1]

    def test_hole_flag(self):
        g = Grid()
        for p in [(0, 0), (1, 0), (0, 1)]:
            g.add_node(*p)
        g.set_area_boundary(1, [1, 2, 3])
        assert g.hole[0] is False
        g.set_area_props(1, AreaProperties(hole=True))
        assert g.hole[0] is True


class TestInOb:
    """in_ob must test the *outer* boundary, not area 1.

    Regression test: in a multi-area grid where area 1 does not contain
    the whole domain, in_ob() previously returned False for points that
    are inside the outer boundary but outside area 1 -- which made the
    advancing-front engine reject valid interior nodes.
    """

    def test_single_area(self, square):
        assert square.in_ob(2500, 2500) is True
        assert square.in_ob(7500, 2500) is False
        assert square.in_ob(2500, 2500) is True

    def test_multi_area_uses_obn(self, multi):
        # (364.94, 2731.78) is inside the outer rectangle but in area 2
        assert multi.in_area(1, 364.94, 2731.78) is False
        assert multi.in_area(2, 364.94, 2731.78) is True
        assert multi.in_ob(364.94, 2731.78) is True

    def test_outside(self, square):
        assert square.in_ob(-1, 2500) is False
        assert square.in_ob(2500, 5001) is False


class TestSegments:
    def test_calc_segments_shared_boundary(self, multi):
        segs = multi.calc_segments()
        # bottom edge of area 1 (shared with the outer boundary)
        # -> area2 == 0 for outer-only segments
        obn_only = [s for s in segs if s[3] == 0]
        shared = [s for s in segs if s[3] != 0]
        assert obn_only, "expected outer-boundary-only segments"
        assert shared, "expected shared (internal) segments"
        # the shared segment 3-6 (5000,2500)-(0,2500) appears as both
        # area directions (area 1 direction first)
        assert any((s[0] == 3 and s[1] == 6 and s[2] == 1 and s[3] == 2)
                   for s in shared)


class TestProperties:
    def test_area_props_defaults(self):
        g = Grid()
        for p in [(0, 0), (1, 0), (0, 1)]:
            g.add_node(*p)
        g.set_area_boundary(1, [1, 2, 3])
        assert g.elength[0] == 200.0
        assert g.stretch_factor[0] == 2.0

    def test_stats(self, square):
        s = square.stats()
        assert s["nn"] == 4
        assert s["ne"] == 0
        assert s["area"] == 1
        assert s["nobn"] == 4
