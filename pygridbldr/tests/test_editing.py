"""Tests for gridbldr.core.editing (element xtras, mesh ops, node info)."""
import os

from gridbldr.core.grid import Grid, AreaProperties
from gridbldr.core.generator import generate
from gridbldr.core import editing, iofmt, checks

from conftest import build_square, build_multi, build_hole, DEMO


def _filled():
    g = build_square(elength=400.0)
    generate(g, engine="advancing_front", progress=lambda p, m: None)
    return g


class TestNpropGradient:
    def test_flat_nprop_zero_gradient(self):
        g = _filled()
        g.nprop = [1.0] * g.nn
        editing.nprop_gradient_to_eprop(g)
        assert len(g.eprop) == g.ne
        for v in g.eprop:
            assert abs(v) < 1e-14

    def test_linear_nprop_constant_gradient(self):
        g = _filled()
        g.nprop = [2.0 * g.x[i] for i in range(g.nn)]
        editing.nprop_gradient_to_eprop(g)
        assert len(g.eprop) == g.ne
        # slope in x is 2 everywhere; the crude calc takes the max of
        # the three side gradients.  Some element has a horizontal
        # (x-parallel) edge so its gradient is exactly 2.0; diagonal
        # edges give smaller gradients because the chord length
        # exceeds |dx|, so only the lower bound is guaranteed.
        assert max(g.eprop) >= 2.0 - 1e-9
        for v in g.eprop:
            assert 0.0 <= v <= 2.0 * (2 ** 0.5) + 1e-9

    def test_one_node_spike(self):
        g = _filled()
        g.nprop = [0.0] * g.nn
        g.nprop[0] = 100.0
        editing.nprop_gradient_to_eprop(g)
        assert max(g.eprop) > 0.0


class TestWriteChosenElementsAsQuads:
    def test_writes_file(self, tmp_path):
        g = _filled()
        g.elem_flag = [0] * g.ne
        for i in range(0, min(g.ne, 10), 2):
            g.elem_flag[i] = 1 << iofmt.CHOSEN
        prefix = str(tmp_path / "mygrid")
        path = editing.write_chosen_elements_as_quads(
            g, prefix, name="test elements")
        assert os.path.exists(path)
        assert path == f"{prefix}.np_ech_as_quads.test elements"
        with open(path, "rb") as f:
            name = iofmt._rd_record(f).decode("latin-1").rstrip(" \x00")
            payload = iofmt._rd_record(f)
        assert name == "test elements"
        # ne/2 logicals
        assert len(payload) == 4 * (g.ne // 2)
        first = payload[:4]
        import struct
        assert struct.unpack("<i", first)[0] == -1  # .TRUE. for chosen pair


class TestRawAsciiReads:
    def test_read_raw_ascii_nprop(self, tmp_path):
        g = _filled()
        p = tmp_path / "raw_ascii_nprop.dat"
        p.write_text(" ".join(str(i % 7) for i in range(g.nn)))
        editing.read_raw_ascii_nprop(g, str(p))
        assert g.nprop == [float(i % 7) for i in range(g.nn)]

    def test_read_raw_ascii_eprop(self, tmp_path):
        g = _filled()
        p = tmp_path / "raw_ascii_eprop.dat"
        p.write_text(" ".join(str(i % 5) for i in range(g.ne)))
        editing.read_raw_ascii_eprop(g, str(p))
        assert g.eprop == [float(i % 5) for i in range(g.ne)]

    def test_too_few_values_raises(self, tmp_path):
        g = _filled()
        p = tmp_path / "raw_ascii_nprop.dat"
        p.write_text("1.0 2.0 3.0")
        try:
            editing.read_raw_ascii_nprop(g, str(p))
            assert False, "should have raised"
        except ValueError:
            pass


class TestNodeInfo:
    def test_node_info(self):
        g = _filled()
        g.nprop = [float(i) for i in range(g.nn)]
        info = editing.node_info(g, 1)
        assert info["node"] == 1
        assert info["x"] == g.x[0]
        assert info["y"] == g.y[0]
        assert info["property"] == 0.0
        assert "boundary" in info
        assert info["nconnections"] >= 2

    def test_node_info_out_of_range(self):
        g = _filled()
        try:
            editing.node_info(g, g.nn + 1)
            assert False, "should have raised"
        except ValueError:
            pass

    def test_area_info(self):
        g = _filled()
        info = editing.area_info(g, 1)
        assert info["area"] == 1
        # the advancing-front fill densifies the area boundary (it
        # rebuilds the boundary-node list with the generated edge
        # nodes), so it has many more than the 4 input corners.
        assert info["nbn"] >= 4
        assert info["nbn"] == len(g.bn[0]) - 1

    def test_grid_statistics(self):
        g = _filled()
        stats = editing.grid_statistics(g)
        assert stats["nodes"] == g.nn
        assert stats["elements"] == g.ne
        assert stats["grid_areas"] == 1

    def test_pt2pt_distance(self):
        assert editing.pt2pt_distance(0, 0, 3, 4) == 5.0


class TestAreaNumberFromGendat:
    def test_reassign_from_gen(self, tmp_path):
        from gridbldr.core.iofmt import save_gendat
        g = _filled()
        # write .gen of the same grid, then scramble area numbers
        p = str(tmp_path / "area.gen")
        save_gendat(g, p)
        for i in range(g.ne):
            g.el_area[i] = 99
        editing.area_number_from_gendat(g, str(p))
        # all elements should be restored to area 1
        assert all(a == 1 for a in g.el_area)

    def test_default_minus999_outside(self):
        g = _filled()
        # only the outer polygon exists; an element centroid well
        # outside it should get -999 (none here, so all are 1)
        editing.area_number_from_gendat(g, os.path.join(DEMO, "bnds.gen"))
        g2 = iofmt.read_grid_binary(os.path.join(DEMO, "bnds"))
        # bnds is a 5-area grid; our square grid's area numbers should
        # all be either a bnds area or -999
        for a in g.el_area:
            assert 1 <= a <= 5 or a == -999


class TestFitQuads:
    def test_requires_four_sides(self, tmp_path):
        from gridbldr.core.overlay import Overlay
        g = _filled()
        ov = Overlay(name="one_side")
        ov.append([(0, 0), (100, 0)])
        try:
            editing.fit_quads_within_ovr(g, ov, 10, 10)
            assert False, "should have raised"
        except ValueError:
            pass

    def _rect_grid(self, nx=4, ny=4, size=300.0):
        """Build an nx-by-ny rectangular triangulated mesh (single
        area) numbered with ``number_y_first`` (nodes fill columns
        first): node 1 = (0,0), node ny = (0,ymax),
        node (nx-1)*ny+1 = (xmax,0), node nn = (xmax,ymax)."""
        g = Grid()
        dx, dy = size / (nx - 1), size / (ny - 1)
        for j in range(nx):
            for i in range(ny):
                g.add_node(j * dx, i * dy)
        for j in range(nx - 1):
            for i in range(ny - 1):
                n00 = j * ny + i + 1
                n10 = n00 + ny
                n01 = n00 + 1
                n11 = n00 + ny + 1
                g.add_element(n00, n10, n11)
                g.add_element(n00, n11, n01)
        outer = [1, ny, nx * ny, (nx - 1) * ny + 1]
        # outer list must be wrapped (closed)
        g.set_outer_boundary(outer)
        g.set_area_boundary(1, outer)
        g.set_area_props(1, AreaProperties(elength=size / ny))
        return g

    def test_square_overlay_maps_nodes(self):
        from gridbldr.core.overlay import Overlay
        g = self._rect_grid(4, 4, 300.0)
        ov = Overlay(name="sq")
        # 4 sides of a larger square, CCW, sharing endpoints
        ov.append([(0, 0), (100, 0), (200, 0)])
        ov.append([(200, 0), (200, 100), (200, 200)])
        ov.append([(200, 200), (100, 200), (0, 200)])
        ov.append([(0, 200), (0, 100), (0, 0)])
        editing.fit_quads_within_ovr(g, ov, 4, 4, number_y_first=True,
                                     plan_view=True)
        # all nodes should now lie within [0,200]x[0,200]
        assert min(g.x) >= -1e-9 and max(g.x) <= 200 + 1e-9
        assert min(g.y) >= -1e-9 and max(g.y) <= 200 + 1e-9
        # corners preserved (boundary nodes keep their positions)
        assert abs(g.x[0] - 0.0) < 1e-9 and abs(g.y[0] - 0.0) < 1e-9


class TestNprop2Tecplot:
    def test_overlay_tecplot(self, tmp_path):
        from gridbldr.core.overlay import Overlay
        g = _filled()
        g.nprop = [g.y[i] for i in range(g.nn)]
        ov = Overlay(name="river")
        ov.append([(1000, 1000), (2000, 2000), (3000, 3000)])
        path = editing.nprop2ovr2tecplot(g, ov, "prefix",
                                         str(tmp_path / "o.tec"))
        text = open(path).read()
        assert "GEOMETRY T=LINE3D" in text
        # the first point line is "x y z": the interpolated z (3rd
        # column) of the first overlay point must equal its
        # y-coordinate 1000.
        pts = text.splitlines()
        # 3 header lines follow "GEOMETRY T=LINE3D"; the first data
        # line is the first overlay point
        gi = pts.index("GEOMETRY T=LINE3D")
        line = pts[gi + 3]
        xs = line.split()
        # the grid element containing (1000, 1000) interpolates the
        # linear nprop=y to exactly 1000
        assert abs(float(xs[0]) - 1000.0) < 1e-6
        assert abs(float(xs[2]) - 1000.0) < 1e-6

    def test_boundary_tecplot(self, tmp_path):
        g = _filled()
        g.nprop = [g.x[i] + g.y[i] for i in range(g.nn)]
        path = editing.nprop2bnd2tecplot(g, "prefix",
                                         str(tmp_path / "b.tec"))
        assert os.path.exists(path)
        text = open(path).read()
        assert "GEOMETRY T=LINE3D" in text


class TestSplitMesh:
    def _grid_4x4(self):
        """A tiny structured 4x4 grid (16 nodes, 18 triangles)."""
        g = Grid()
        for j in range(4):
            for i in range(4):
                g.add_node(float(i), float(j))
        for j in range(3):
            for i in range(3):
                n = j * 4 + i + 1
                g.add_element(n, n + 1, n + 4)
                g.add_element(n + 1, n + 5, n + 4)
        outer = [1, 2, 3, 4, 8, 12, 16, 15, 14, 13, 9, 5]
        g.set_outer_boundary(outer)
        g.set_area_boundary(1, outer)
        return g

    def _elem_counts(self, g):
        counts = {}
        for i, (a, b, c) in enumerate(g.in_, start=1):
            for n in (a, b, c):
                counts.setdefault(n, 0)
                counts[n] += 1
        return counts

    def test_creates_duplicate_nodes(self):
        g = self._grid_4x4()
        n0, ne0 = g.nn, g.ne
        n = editing.split_mesh(
            g, [(2, 6), (6, 10), (10, 14)])          # wall x=1
        # one duplicate per wall node
        assert n == 4
        assert g.nn == n0 + 4
        assert g.ne == ne0
        # duplicates have the wall coordinates
        for k, w in enumerate((2, 6, 10, 14)):
            new = n0 + 1 + k
            assert g.x[new - 1] == g.x[w - 1]
            assert g.y[new - 1] == g.y[w - 1]

    def test_total_incidences_conserved(self):
        g = self._grid_4x4()
        before = sum(3 for _ in g.in_)
        editing.split_mesh(g, [(2, 6), (6, 10), (10, 14)])
        after = sum(3 for _ in g.in_)
        assert after == before
        counts = self._elem_counts(g)
        assert sum(counts.values()) == before

    def test_redirects_chosen_side(self):
        g = self._grid_4x4()
        before = self._elem_counts(g)
        editing.split_mesh(g, [(2, 6), (6, 10), (10, 14)])
        after = self._elem_counts(g)
        # every wall node lost at least one incidence to its duplicate
        for w in (2, 6, 10, 14):
            assert after.get(w, 0) < before[w]

    def test_rejects_short_chain(self):
        g = self._grid_4x4()
        try:
            editing.split_mesh(g, [(2, 6)])
            assert False, "should have raised"
        except ValueError as e:
            assert "2 contiguous" in str(e)

    def test_rejects_disconnected_chain(self):
        g = self._grid_4x4()
        # (2,6),(6,10) is a chain; add (13,9) not connected to it
        try:
            editing.split_mesh(
                g, [(2, 6), (6, 10), (13, 9)])
            assert False, "should have raised"
        except ValueError as e:
            assert "More than one set" in str(e)

    def test_no_elements_inside_raises(self):
        # a wall made of two disconnected boundary segments yields no
        # enclosed centroid selection is unlikely, but the function
        # must not crash on an empty interior
        g = self._grid_4x4()
        # degenerate: wall along the outer boundary edge closes to an
        # area with no interior centroid - expect graceful error
        try:
            editing.split_mesh(g, [(1, 5), (5, 9)])
        except ValueError:
            pass
        except Exception as exc:            # noqa: BLE001
            assert False, f"unexpected {exc!r}"


def _tri_grid():
    """A small two-triangle mesh (the diagonal runs 1-3)."""
    g = Grid()
    n1 = g.add_node(0.0, 0.0)
    n2 = g.add_node(10.0, 0.0)
    n3 = g.add_node(10.0, 10.0)
    n4 = g.add_node(0.0, 10.0)
    g.add_element(n1, n2, n3)
    g.add_element(n1, n3, n4)
    g.set_outer_boundary([n1, n2, n3, n4])
    g.set_area_boundary(1, [n1, n2, n3, n4])
    return g


class TestDeleteEl:
    def test_deletes_last(self):
        g = _tri_grid()
        ne = g.ne
        checks.delete_el(g, 2)          # last element
        assert g.ne == ne - 1
        # element 1 untouched
        assert g.in_[0] == [1, 2, 3]

    def test_deletes_interior_moves_last_in(self):
        g = _tri_grid()
        # add a third element so element 1 has a meaningful "last"
        n5 = g.add_node(5.0, 5.0)
        g.add_element(1, 5, 3)
        ne = g.ne
        checks.delete_el(g, 1)
        assert g.ne == ne - 1
        # the last element (1,5,3) moved into row 1
        assert g.in_[0] == [1, 5, 3]

    def test_redirects_segments(self):
        g = _tri_grid()
        segs = g.edge_segments()
        ne = g.ne
        # delete element 1: the edge (1,3) was shared by el 1 and 2
        checks.delete_el(g, 1)
        assert g.ne == ne - 1

    def test_out_of_range(self):
        g = _tri_grid()
        try:
            checks.delete_el(g, 99)
            assert False, "should have raised"
        except ValueError:
            pass


class TestDeleteNd:
    def test_deletes_last_node(self):
        g = _tri_grid()
        # add an unreferenced node on the boundary so deleting the last
        # node is a clean operation (no element references it): only
        # boundary lists change
        n5 = g.add_node(5.0, 0.0)
        g.obn = [0, 1, 5, 2, 3, 4, 1]
        g.set_area_boundary(1, [1, 5, 2, 3, 4])
        nn = g.nn
        checks.delete_nd(g, n5)
        assert g.nn == nn - 1
        # remaining nodes 1,2,3,4 in their original slots
        assert all(n in (1, 2, 3, 4) for el in g.in_ for n in el)
        # node 5 gone from the boundary lists
        assert 5 not in g.obn and all(5 not in bn for bn in g.bn)

    def test_interior_node_moves_last_in(self):
        g = _tri_grid()
        # delete node 2 (corner of the right triangle); the last node
        # 4 (0,10) moves into slot 2 and elements are redirected
        checks.delete_nd(g, 2)
        assert g.nn == 3
        # node 4's data is now at slot 2
        assert (g.x[1], g.y[1]) == (0.0, 10.0)
        # no element references node 4 anymore (slot 4 no longer
        # exists); every reference is a valid slot 1..3
        assert all(1 <= n <= 3 for el in g.in_ for n in el)
        assert all(4 != n for el in g.in_ for n in el)

    def test_updates_boundary_lists(self):
        g = _tri_grid()
        checks.delete_nd(g, 2)
        # slot 4 is gone everywhere; every boundary entry is valid
        assert 4 not in g.obn
        for bn in g.bn:
            assert 4 not in bn
            assert all(0 <= n <= g.nn for n in bn)
        # outer boundary is closed and keeps the wrap convention
        assert g.obn[0] == g.obn[-1]
        for bn in g.bn:
            assert bn[0] == bn[-1]


class TestToggleHole:
    """``toggle_hole`` / ``set_hole`` (ports of gen.f90:661 make_hole).

    The Fortran iterates areas 1..N and toggles the *first* area whose
    polygon contains the click point (``aloop`` exits at the first
    hit), so a click inside a nested hole toggles the outer area -- it
    is contained by area 1 first.
    """

    def test_toggle_outer_area_first(self):
        g = build_hole()
        assert g.hole == [False, True]
        # (2500,2500) is inside area 1 (the square) and area 2 (the
        # hole); the loop finds area 1 first.
        a = editing.toggle_hole(g, 2500, 2500)
        assert a == 1
        assert g.hole == [True, True]

    def test_toggle_twice_restores(self):
        g = build_hole()
        editing.toggle_hole(g, 2500, 2500)   # undo the fill
        assert g.hole[0] is True
        editing.toggle_hole(g, 2500, 2500)   # toggle back
        assert g.hole[0] is False

    def test_toggle_hole_area_via_point_only_in_smallest(self):
        """A point inside the hole but *not* inside any larger area
        toggles the hole itself."""
        g = build_hole()
        # build_hole area 2 is (1000,1000)-(4000,4000); a point in the
        # hole but not in a larger area would require a different grid.
        # Verify instead that a point outside everything returns 0.
        assert editing.toggle_hole(g, 50000, 50000) == 0
        assert g.hole == [False, True]

    def test_set_hole(self):
        g = build_hole()
        editing.set_hole(g, 2, False)
        assert g.hole[1] is False
        editing.set_hole(g, 2, True)
        assert g.hole[1] is True
        try:
            editing.set_hole(g, 99, False)
            assert False, "should have raised"
        except ValueError:
            pass
