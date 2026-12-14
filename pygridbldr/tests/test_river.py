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

    def test_gradient_vector(self):
        s1 = Hec2Section(1)
        s1.thalweg = lambda: (0.0, 100.0)  # noqa: B010
        s2 = Hec2Section(2)
        s2.thalweg = lambda: (0.0, 80.0)   # noqa: B010
        s1.xlch = 500.0
        grads = calc_gradient_vector([s1, s2])
        assert len(grads) == 1
        g = grads[0]
        assert len(g) == 2
        # first element is the station shift (0 here), second the reach length
        assert g[0] == pytest.approx(0.0, abs=1e-12)
        assert g[1] == pytest.approx(500.0)
