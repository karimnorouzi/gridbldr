"""Tests for the structured ("simple") grid generators.

Covers ``gridbldr.core.simplegen`` -- the Python port of the GRID
BUILDER Chapter-2 generators (Fortran ``new.f90`` / ``gendat.f90``):

* ``rectangular_grid``        uniform rectangular mesh
* ``read_glines``             .GLINES grid-line file reader
* ``rectangular_variable_grid`` rectangular mesh from .GLINES spacing
* ``wedge_grid``              radially-symmetric wedge mesh
* ``layered_grid``            layered cross-section mesh
"""
import math

import pytest

from gridbldr.core.simplegen import (
    rectangular_grid,
    read_glines,
    rectangular_variable_grid,
    wedge_grid,
    layered_grid,
    describe_generator,
)

from gridbldr.core.grid import Grid


# ----------------------------------------------------------------------
# rectangular_grid (uniform)
# ----------------------------------------------------------------------
class TestRectangularGrid:
    def test_counts_and_bounds(self):
        g = rectangular_grid("rect", 0.0, 100.0, 0.0, 50.0,
                             nx=6, ny=4)
        assert isinstance(g, Grid)
        assert g.title[0] == "rect"
        assert g.nn == 6 * 4
        assert g.ne == 2 * (6 - 1) * (4 - 1)
        assert g.area == 1
        assert g.xmin == pytest.approx(0.0)
        assert g.xmax == pytest.approx(100.0)
        assert g.ymin == pytest.approx(0.0)
        assert g.ymax == pytest.approx(50.0)

    def test_node_spacing(self):
        g = rectangular_grid("rect", 0.0, 100.0, 10.0, 60.0,
                             nx=6, ny=4)
        xs = sorted({round(g.x[i], 9) for i in range(g.nn)})
        ys = sorted({round(g.y[i], 9) for i in range(g.nn)})
        assert xs == [0.0, 20.0, 40.0, 60.0, 80.0, 100.0]
        assert len(ys) == 4
        for got, want in zip(ys, [10.0, 26.6666667, 43.3333333, 60.0]):
            assert got == pytest.approx(want, abs=1e-6)

    def test_outer_boundary_closed(self):
        g = rectangular_grid("r", 0.0, 30.0, 0.0, 20.0, nx=4, ny=3)
        ob = g.obn
        assert len(ob) >= 4
        # Fortran wrap convention: obn[0] == obn[-1]
        assert ob[0] == ob[-1]
        # area 1 boundary mirrors the outer boundary
        assert g.bn[0][0] == g.bn[0][-1]

    def test_elength_area_props(self):
        g = rectangular_grid("r", 0.0, 20.0, 0.0, 10.0, nx=3, ny=3)
        assert g.elength[0] == pytest.approx(5.0)    # min cell size
        assert g.y_elength[0] == pytest.approx(5.0)
        assert g.stretch_factor[0] == pytest.approx(1.0)
        assert g.ndrop_rate[0] == 1

    def test_explicit_elength(self):
        g = rectangular_grid("r", 0.0, 40.0, 0.0, 40.0, nx=5, ny=5,
                             elength=13.0)
        assert g.elength[0] == pytest.approx(13.0)

    def test_bad_args(self):
        with pytest.raises(ValueError):
            rectangular_grid("r", 0.0, 10.0, 0.0, 10.0, nx=1, ny=2)
        with pytest.raises(ValueError):
            rectangular_grid("r", 10.0, 0.0, 0.0, 10.0, nx=3, ny=3)

    def test_produces_valid_triangles(self):
        g = rectangular_grid("r", 0.0, 20.0, 0.0, 20.0, nx=3, ny=3)
        for a, b, c in g.in_:
            assert 1 <= a <= g.nn
            assert 1 <= b <= g.nn
            assert 1 <= c <= g.nn
            assert len({a, b, c}) == 3
            assert g.el_area[g.in_.index([a, b, c])] == 1


# ----------------------------------------------------------------------
# read_glines / rectangular_variable_grid
# ----------------------------------------------------------------------
class TestReadGlines:
    def test_parse_basic(self, tmp_path):
        p = tmp_path / "test.glines"
        p.write_text("NX 4\n0.0 10.0 30.0 70.0\nNY 3\n0.0 5.0 15.0\n")
        xs, ys = read_glines(str(p))
        assert xs == [0.0, 10.0, 30.0, 70.0]
        assert ys == [0.0, 5.0, 15.0]

    def test_missing_header_raises(self, tmp_path):
        p = tmp_path / "bad.glines"
        p.write_text("1.0 2.0\n")
        with pytest.raises(ValueError):
            read_glines(str(p))

    def test_invalid_number(self, tmp_path):
        p = tmp_path / "bad2.glines"
        p.write_text("NX 2\n0.0 oops\nNY 2\n0.0 1.0\n")
        with pytest.raises(ValueError):
            read_glines(str(p))

    def test_duplicates_removed(self, tmp_path):
        p = tmp_path / "dup.glines"
        p.write_text("NX 3\n0.0 5.0 5.0\nNY 2\n0.0 8.0\n")
        xs, ys = read_glines(str(p))
        assert xs == [0.0, 5.0]
        assert ys == [0.0, 8.0]

    def test_unsorted_input_sorted(self, tmp_path):
        p = tmp_path / "unsrt.glines"
        p.write_text("NX 3\n30.0 0.0 10.0\nNY 2\n5.0 0.0\n")
        xs, ys = read_glines(str(p))
        assert xs == [0.0, 10.0, 30.0]
        assert ys == [0.0, 5.0]

    def test_empty_file(self, tmp_path):
        p = tmp_path / "empty.glines"
        p.write_text("")
        with pytest.raises(ValueError):
            read_glines(str(p))


class TestRectangularVariableGrid:
    def test_variable_spacing(self):
        xs = [0.0, 10.0, 30.0, 70.0]
        ys = [0.0, 5.0, 15.0]
        g = rectangular_variable_grid("var", xs, ys)
        assert g.nn == 4 * 3
        assert g.ne == 2 * 3 * 2
        # first column x = 0, 10, 30, 70
        col_x = [g.x[i] for i in range(0, 12, 3)]
        assert col_x == [0.0, 10.0, 30.0, 70.0]
        # derived element length = min dx/dy = 5.0
        assert g.elength[0] == pytest.approx(5.0)

    def test_explicit_elength(self):
        g = rectangular_variable_grid("var", [0.0, 1.0, 3.0],
                                      [0.0, 2.0], elength=0.5)
        assert g.elength[0] == pytest.approx(0.5)

    def test_boundary_closed_and_valid(self):
        g = rectangular_variable_grid("var", [0.0, 10.0, 40.0],
                                      [0.0, 20.0])
        assert g.obn[0] == g.obn[-1]
        assert g.bn[0][0] == g.bn[0][-1]
        for a, b, c in g.in_:
            assert len({a, b, c}) == 3

    def test_needs_two_lines(self):
        with pytest.raises(ValueError):
            rectangular_variable_grid("var", [0.0, 1.0], [0.0])


# ----------------------------------------------------------------------
# wedge_grid
# ----------------------------------------------------------------------
class TestWedgeGrid:
    def test_counts(self):
        g = wedge_grid("wedge", 10.0, 50.0, 0.0, 90.0,
                       n_radial=5, n_arc=4)
        assert g.nn == 5 * 4
        assert g.ne == 2 * (5 - 1) * (4 - 1)

    def test_radius_range(self):
        g = wedge_grid("wedge", 10.0, 50.0, 0.0, 90.0, 3, 3)
        rs = [math.hypot(g.x[i], g.y[i]) for i in range(g.nn)]
        assert min(rs) == pytest.approx(10.0)
        assert max(rs) == pytest.approx(50.0)

    def test_angle_offset_theta_min(self):
        # theta_min = 90 deg should place the first radial line on +y axis
        g = wedge_grid("wedge", 1.0, 2.0, 90.0, 180.0, 2, 2)
        # bottom row (r=1): j=0 at theta=90 -> (0,1), j=1 at 180 -> (-1,0)
        p0 = (g.x[0], g.y[0])
        p1 = (g.x[1], g.y[1])
        assert p0[0] == pytest.approx(0.0, abs=1e-9)
        assert p0[1] == pytest.approx(1.0, abs=1e-9)
        assert p1[0] == pytest.approx(-1.0, abs=1e-9)
        assert p1[1] == pytest.approx(0.0, abs=1e-9)

    def test_bad_args(self):
        with pytest.raises(ValueError):
            wedge_grid("w", 50.0, 10.0, 0.0, 90.0, 3, 3)
        with pytest.raises(ValueError):
            wedge_grid("w", 10.0, 50.0, 90.0, 90.0, 3, 3)
        with pytest.raises(ValueError):
            wedge_grid("w", 10.0, 50.0, 0.0, 90.0, 1, 3)


# ----------------------------------------------------------------------
# layered_grid
# ----------------------------------------------------------------------
class TestLayeredGrid:
    def _grid(self, n_layers=2):
        # 2 control points, 2 layers
        cps = [
            [0.0, 0.0, 10.0, 20.0],      # x, base, top layer1, top layer2
            [100.0, 0.0, 15.0, 25.0],
        ]
        return layered_grid("layered", cps, [2, 2], n_layers,
                            plan_view=False)

    def test_counts(self):
        g = self._grid()
        # each column: 1 base + (2-1) layer1 interior + (2-1) layer2
        # interior = 3 rows -> 3 * 2 cols = 6 nodes
        assert g.nn == 6
        assert g.ne == 2 * (2 - 1) * (3 - 1)

    def test_cross_section_flag(self):
        g = self._grid()
        assert g.plan_view is False

    def test_column_elevations_match_fortran(self):
        # Fortran layer_gen: nnlyr=[2,2] places nodes at the interval
        # boundaries -- col0 = [base, top1, top2] = [0, 10, 20],
        # col1 = [0, 15, 25] (layer1 0->15, layer2 15->25).
        g = self._grid()
        # col 0 spans rows 0..2, col 1 rows 3..5
        c0 = [g.y[j] for j in range(3)]
        c1 = [g.y[3 + j] for j in range(3)]
        assert c0 == pytest.approx([0.0, 10.0, 20.0])
        assert c1 == pytest.approx([0.0, 15.0, 25.0])

    def test_npts3_places_midpoint(self):
        cps = [[0.0, 0.0, 10.0, 20.0], [100.0, 0.0, 15.0, 25.0]]
        g = layered_grid("layered", cps, [3, 2], 2, plan_view=False)
        nrows = g.nn // 2
        # npts=[3,2]: layer1 divides into 2 intervals -> base, mid, top;
        # layer2 (npts=2) contributes only its top.
        c0 = [g.y[j] for j in range(nrows)]
        c1 = [g.y[nrows + j] for j in range(nrows)]
        assert c0 == pytest.approx([0.0, 5.0, 10.0, 20.0])
        assert c1 == pytest.approx([0.0, 7.5, 15.0, 25.0])

    def test_bad_npts_length(self):
        cps = [[0.0, 0.0, 10.0, 20.0], [100.0, 0.0, 15.0, 25.0]]
        with pytest.raises(ValueError):
            layered_grid("lay", cps, [2], 2, plan_view=False)

    def test_single_control_point(self):
        cps = [[0.0, 0.0, 10.0]]
        with pytest.raises(ValueError):
            layered_grid("lay", cps, [2], 1, plan_view=False)


# ----------------------------------------------------------------------
# describe_generator introspection helper
# ----------------------------------------------------------------------
class TestDescribeGenerator:
    def test_known_names(self):
        assert "rectangular" in describe_generator("rectangular").lower()
        assert "rectangular" in describe_generator(
            "rectangular_variable").lower()
        assert "wedge" in describe_generator("wedge").lower()
        assert "layered" in describe_generator("layered").lower()
        assert "glines" in describe_generator(
            "rectangular_variable").lower()

    def test_unknown_name_passthrough(self):
        assert describe_generator("mystery") == "mystery"
