"""Tests for gridbldr.core.river (reach files, HEC2 cross sections)."""
import pytest

from gridbldr.core.river import (
    read_reach,
    save_reach,
    cseg_2_reach,
    Hec2Section,
    read_hec2_data,
    xs_elev,
    calc_gradient_vector,
    section_gradient_vectors,
    order_nodes,
    hec2_to_reach,
    hec2_elevations,
    pt_on_line,
)


class TestReachIO:
    def test_roundtrip(self, tmp_path):
        rows = [(1, 100.0), (2, 150.0), (3, 120.0)]
        p = str(tmp_path / "r.reach.myriver")
        save_reach(p, "myriver", rows)
        name, got = read_reach(p)
        assert name == "myriver"
        assert got == rows

    def test_read_with_comments(self, tmp_path):
        p = tmp_path / "r.reach"
        p.write_text("river\n  1 100.0\n  2 150.0\n  ! comment line\n  3 120.0\n")
        name, rows = read_reach(str(p))
        assert name == "river"
        assert len(rows) == 3
        assert rows[-1] == (3, 120.0)


class TestCseg2Reach:
    def test_chain(self):
        segs = [(5, 6), (1, 2), (2, 3), (4, 5), (3, 4)]
        chain = cseg_2_reach(segs)
        assert len(chain) == 6
        # contains every node exactly once
        assert sorted(chain) == [1, 2, 3, 4, 5, 6]
        # consecutive entries must be a segment (or reversed segment)
        segset = {frozenset(s) for s in segs}
        for a, b in zip(chain, chain[1:]):
            assert frozenset((a, b)) in segset

    def test_start_node(self):
        segs = [(1, 2), (2, 3)]
        chain = cseg_2_reach(segs, start=3)
        assert chain[0] == 3
        assert chain[-1] == 1


class TestHec2:
    def test_read_x1_gr(self, tmp_path):
        p = tmp_path / "xs.HEC2"
        p.write_text(
            "T1 some header\n"
            "X1 1 4 0.0 100.0\n"
            "GR   10.0 0.0  20.0 25.0  30.0 50.0  40.0 75.0\n"
            "X1 2 0\n"
        )
        secs = read_hec2_data(str(p))
        assert len(secs) == 1
        s = secs[0]
        assert s.secno == 1
        assert s.nstations == 4
        assert s.station == [0.0, 25.0, 50.0, 75.0]
        assert s.elev == [10.0, 20.0, 30.0, 40.0]
        assert s.stchl == 0.0 and s.stchr == 100.0

    def test_thalweg(self):
        s = Hec2Section(1)
        s.station = [0.0, 25.0, 50.0]
        s.elev = [10.0, 5.0, 20.0]
        assert s.thalweg() == (25.0, 5.0)
        assert s.min_elev() == 5.0

    def test_xs_elev_interp(self):
        s = Hec2Section(1)
        s.station = [0.0, 50.0]
        s.elev = [10.0, 20.0]
        # halfway -> 15.0
        assert xs_elev(s, 25.0) == pytest.approx(15.0)

    def test_section_gradient_vectors(self):
        s1 = Hec2Section(1)
        s1.thalweg = lambda: (0.0, 100.0)  # noqa: B010
        s2 = Hec2Section(2)
        s2.thalweg = lambda: (0.0, 80.0)   # noqa: B010
        s1.xlch = 500.0
        grads = section_gradient_vectors([s1, s2])
        assert len(grads) == 1
        g = grads[0]
        assert len(g) == 2
        # first element is the station shift (0 here), second the reach length
        assert g[0] == pytest.approx(0.0, abs=1e-12)
        assert g[1] == pytest.approx(500.0)


class TestCalcGradientVector:
    """Fortran rivers.f90 ``calc_gradient_vector``: per-element gradient
    of ``nprop`` into ``(evx, evy)``."""

    def _grid(self, pts, nprop):
        from gridbldr.core.grid import Grid
        g = Grid()
        for x, y in pts:
            g.add_node(x, y)
        g.add_element(1, 2, 3)      # one triangle
        g.nprop = list(nprop)
        return g

    def test_linear_ramp_in_x(self):
        # nprop = x  ->  gradient (vx, vy) = (-1, 0)
        g = self._grid([(0.0, 0.0), (2.0, 0.0), (0.0, 2.0)],
                       [0.0, 2.0, 0.0])
        (vx, vy) = calc_gradient_vector(g)[0]
        assert vx == pytest.approx(-1.0, abs=1e-9)
        assert vy == pytest.approx(0.0, abs=1e-9)

    def test_linear_ramp_in_y(self):
        # nprop = y  ->  gradient (vx, vy) = (0, -1)
        g = self._grid([(0.0, 0.0), (2.0, 0.0), (0.0, 2.0)],
                       [0.0, 0.0, 2.0])
        (vx, vy) = calc_gradient_vector(g)[0]
        assert vx == pytest.approx(0.0, abs=1e-9)
        assert vy == pytest.approx(-1.0, abs=1e-9)

    def test_matches_vector_calc_velocity_with_unit_k(self):
        # calc_velocity with kx=ky=1 and no porosity must agree.
        from gridbldr.core.vector import calc_velocity, MProps
        g = self._grid([(0.0, 0.0), (2.0, 0.0), (1.0, 2.0)],
                       [1.0, 3.0, 2.0])
        mp = MProps()
        # force unit conductivity, unit porosity
        mp.kxx[1] = 1.0
        mp.kyy[1] = 1.0
        mp.por[1] = 1.0
        vv = calc_velocity(g, mp, darcy=True, head_at=lambda n: g.nprop[n-1])
        gv = calc_gradient_vector(g)[0]
        assert gv[0] == pytest.approx(vv[0][0], abs=1e-12)
        assert gv[1] == pytest.approx(vv[0][1], abs=1e-12)


def _mk_sec(station, elev, stchl=0.0, stchr=100.0, xlch=50.0):
    """Build a single Hec2Section with explicit data."""
    s = Hec2Section(1)
    s.station = list(station)
    s.elev = list(elev)
    s.stchl = stchl
    s.stchr = stchr
    s.xlch = xlch
    return s


class TestPtOnLine:
    def test_on_line(self):
        # point on the line from (0,0) to (10,0) -> 0
        assert pt_on_line(5.0, 0.0, 0.0, 0.0, 10.0, 0.0) == pytest.approx(0.0)

    def test_side(self):
        # above the x-axis -> positive; below -> negative
        assert pt_on_line(5.0, 1.0, 0.0, 0.0, 10.0, 0.0) > 0.0
        assert pt_on_line(5.0, -1.0, 0.0, 0.0, 10.0, 0.0) < 0.0


class TestHec2ToReach:
    def test_places_sections_along_reach(self):
        # reach cumulative [0, 50, 150]; three sections xlch=50 each.
        # scaled positions land at x = 50, 100 (interior) and the last
        # section (wsum == total reach) clamps to the reach end.
        reach = [(0.0, 0.0), (50.0, 0.0), (150.0, 0.0)]
        secs = [_mk_sec([0.0, 50.0, 100.0], [10.0, 5.0, 10.0],
                        xlch=50.0) for _ in range(3)]
        out = hec2_to_reach(secs, reach)
        assert len(out) == 3
        xs = [p[1][0] for p in out]
        assert xs == pytest.approx([50.0, 100.0, 150.0])

    def test_bank_offsets_perpendicular(self):
        # section placed at x=50 on segment (50,0)->(150,0): dl=100,
        # half width = (stchr - stchl)/2 = 50 -> banks at y = +/- 50.
        reach = [(0.0, 0.0), (50.0, 0.0), (150.0, 0.0)]
        sec = _mk_sec([0.0, 50.0, 100.0], [10.0, 5.0, 10.0],
                      stchl=0.0, stchr=100.0, xlch=50.0)
        out = hec2_to_reach([sec, sec, sec], reach)
        (xl, yl), (xc, yc), (xr, yr) = out[0]
        assert (xc, yc) == pytest.approx((50.0, 0.0))
        assert (xl, yl) == pytest.approx((50.0, -50.0))
        assert (xr, yr) == pytest.approx((50.0, 50.0))

    def test_scaling(self):
        # HEC2 total = 200, reach total = 100 -> factor 0.5; first
        # section lands at the reach midpoint, second at the end.
        reach = [(0.0, 0.0), (50.0, 0.0), (100.0, 0.0)]
        s1 = _mk_sec([0.0, 50.0, 100.0], [10.0, 5.0, 10.0], xlch=100.0)
        s2 = _mk_sec([0.0, 50.0, 100.0], [10.0, 5.0, 10.0], xlch=100.0)
        out = hec2_to_reach([s1, s2], reach)
        assert len(out) == 2
        xs = [p[1][0] for p in out]
        assert xs == pytest.approx([50.0, 100.0])

    def test_empty(self):
        out = hec2_to_reach([], [(0.0, 0.0), (10.0, 0.0)])
        assert out == []


class TestHec2Elevations:
    def _grid(self, pts):
        from gridbldr.core.grid import Grid
        g = Grid()
        for x, y in pts:
            g.add_node(x, y)
        return g

    def _secs(self):
        # two identical v-shaped sections (stchl=0, stchr=100) so that
        # the first section's thalweg (station 50) is the lowest point.
        return [_mk_sec([0.0, 50.0, 100.0], [10.0, 0.0, 10.0],
                        stchl=0.0, stchr=100.0, xlch=50.0),
                _mk_sec([0.0, 50.0, 100.0], [10.0, 0.0, 10.0],
                        stchl=0.0, stchr=100.0, xlch=50.0)]

    def test_assigns_nprop(self):
        # straight reach along x-axis 0..100.  Two sections each xlch=50
        # span the reach.  A node at the reach start projects to station
        # 50 -> thalweg elevation 0; a node a quarter of the way along
        # (projected station 25) gets the interpolated value 5.
        reach = [(0.0, 0.0), (100.0, 0.0)]
        secs = self._secs()
        xsg = hec2_to_reach(secs, reach)
        g = self._grid([(0.0, 0.0), (25.0, 0.0), (50.0, 0.0),
                        (75.0, 0.0)])
        hec2_elevations(g, secs, xsg, reach,
                        reach_lengths=[0.0, 100.0])
        assert len(g.nprop) == g.nn
        # node at the reach start -> thalweg elevation
        assert g.nprop[0] == pytest.approx(0.0, abs=1e-6)
        # node at x=25 -> halfway up the left limb
        assert 4.0 < g.nprop[1] < 6.0

    def test_no_sections(self):
        from gridbldr.core.grid import Grid
        g = Grid()
        g.add_node(0.0, 0.0)
        hec2_elevations(g, [], [], [(0.0, 0.0), (10.0, 0.0)])
        # no crash -- key: no exception
        assert g.nn == 1

    def test_left_right_consistency(self):
        # With a symmetric section and reach along x, the interpolated
        # elevation at two nodes symmetric about the reach centre should
        # match (both banks same distance from the thalweg).
        reach = [(0.0, 0.0), (100.0, 0.0)]
        secs = self._secs()
        xsg = hec2_to_reach(secs, reach)
        g = self._grid([(0.0, 20.0), (0.0, -20.0)])
        hec2_elevations(g, secs, xsg, reach, [0.0, 100.0])
        assert g.nprop[0] == pytest.approx(g.nprop[1])


class TestOrderNodes:
    def _el(self, a, b, c):
        return [a, b, c]

    def test_keeps_cyclic_pair(self):
        # local positions (1,2): keep
        assert order_nodes(1, 10, 20, [self._el(10, 20, 30)]) == (10, 20)
        # (2,3): keep
        assert order_nodes(1, 20, 30, [self._el(10, 20, 30)]) == (20, 30)
        # (3,1): keep
        assert order_nodes(1, 30, 10, [self._el(10, 20, 30)]) == (30, 10)

    def test_reverses_anti_cyclic_pair(self):
        # (2,1) -> (1,2)
        assert order_nodes(1, 20, 10, [self._el(10, 20, 30)]) == (10, 20)
        # (3,2) -> (2,3)
        assert order_nodes(1, 30, 20, [self._el(10, 20, 30)]) == (20, 30)
        # (1,3) -> (3,1)
        assert order_nodes(1, 10, 30, [self._el(10, 20, 30)]) == (30, 10)
