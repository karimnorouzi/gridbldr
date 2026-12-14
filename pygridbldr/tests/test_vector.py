"""Tests for gridbldr.core.vector (mprops, velocity, evec/fld/vtk)."""
import math
import os

import pytest

from gridbldr.core.grid import Grid
from gridbldr.core.generator import generate
from gridbldr.core.vector import (
    MProps,
    read_mprops,
    calc_velocity,
    save_evec_ascii,
    read_evec_ascii,
    read_evec_binary,
    vectors_to_fld,
    write_vtk_legacy,
    write_quiver_png,
)

from conftest import build_square, DEMO


def _filled():
    g = build_square(elength=400.0)
    generate(g, engine="advancing_front", progress=lambda p, m: None)
    return g


class TestMProps:
    def test_read_simple(self, tmp_path):
        p = tmp_path / "test.mprops"
        p.write_text(
            "MATERIAL # 1\n"
            "   *CONDUCTIVITY\n"
            "     KXX 1.0e-5  KYY 2.0e-5  KZZ 3.0e-5\n"
            "   *POROSITY\n"
            "     POR 0.25\n"
            "MATERIAL # 2\n"
            "   *CONDUCTIVITY\n"
            "     KXX 1.0e-6  KYY 1.0e-6  KZZ 1.0e-6\n"
        )
        mp = read_mprops(str(p))
        assert set(mp.materials) == {1, 2}
        assert mp.conductivity(1) == (1.0e-5, 2.0e-5)
        assert mp.por[1] == 0.25
        assert mp.porosity(2) == MProps().porosity(2)  # default retained

    def test_conductivity_default(self):
        mp = MProps()
        # material not listed -> default K
        assert mp.conductivity(1, 1.0e-6) == (1.0e-6, 1.0e-6)


class TestVelocity:
    def test_zero_on_flat_head(self):
        g = _filled()
        g.nprop = [1.0] * g.nn
        ev = calc_velocity(g)
        assert len(ev) == g.ne
        # all velocities must be ~zero on a flat head surface
        for vx, vy in ev:
            assert abs(vx) < 1e-14 and abs(vy) < 1e-14

    def test_linear_head_gives_negative_gradient(self):
        g = _filled()
        # head decreasing in +x: h = -x  => grad h points -x => vx > 0
        g.nprop = [-g.x[i] for i in range(g.nn)]
        ev = calc_velocity(g, darcy=True, k_default=1.0e-6)
        vxs = [vx for vx, _ in ev]
        # overwhelming majority must be positive (flow downhill in +x)
        assert sum(1 for v in vxs if v > 0) > 0.9 * g.ne
        # magnitudes sensible (dl ~ element size scale)
        assert max(abs(v) for v in vxs) < 1.0

    def test_darcy_divides_by_porosity(self):
        g = _filled()
        g.nprop = [-g.x[i] for i in range(g.nn)]
        ev_d = calc_velocity(g, darcy=True, k_default=1.0e-6)
        ev_p = calc_velocity(g, darcy=False, k_default=1.0e-6, n_default=0.5)
        # pore velocity doubles when porosity is 0.5
        for (a, _), (b, _) in zip(ev_d, ev_p):
            assert b == pytest.approx(2.0 * a, abs=1e-12)


class TestEvecIO:
    def test_roundtrip(self, tmp_path):
        ev = [(1.0, 2.0), (3.0, 4.0), (-1.5, 0.5)]
        p = str(tmp_path / "v.evec")
        save_evec_ascii(p, ev, name="vel")
        name, rows, _ = read_evec_ascii(p)
        assert name == "vel"
        assert len(rows) == 3
        for (ex, ey), (ax, ay) in zip(ev, rows):
            assert ax == pytest.approx(ex)
            assert ay == pytest.approx(ey)

    def test_fld_components(self, tmp_path):
        g = _filled()
        ev = [(1.0, 2.0)] * g.ne
        base = str(tmp_path / "vel.fld")
        vectors_to_fld(g, ev, base)
        for suffix in ("", "_vx", "_vy"):
            assert os.path.exists(base[:-4] + suffix + ".fld")

    def test_read_real_demo(self):
        """The demo evec file stores float32 element vectors for a
        1729-element grid ('mygrid').  Its second record holds
        ne * 2 * float32 = 13832 bytes; there is no third record so
        plot parameters are generated from the vector magnitudes."""
        grid = Grid()
        # placeholder element topology; read_evec_binary only needs ne
        for i in range(1729):
            grid.add_element(1, 2, 3)
        name, ev, plot = read_evec_binary(
            os.path.join(DEMO, "mydata",
                         "mygrid.evec.flow2d velocity vectors"),
            grid)
        assert name == "Elemental velocities"
        assert len(ev) == 1729
        # a few spot checks against values verified from the raw bytes
        assert abs(ev[0][0] - (-0.019986094906926155)) < 1e-5
        assert abs(ev[0][1] - (0.05217835307121277)) < 1e-5
        # no 3rd record -> plot params fall back to magnitudes
        mags = [math.hypot(vx, vy) for vx, vy in ev]
        vmax = max(mags)
        assert plot == (1729, 1, vmax, vmax)
        # vmax matches what a direct read of the raw bytes gives
        assert abs(vmax - 0.6966454875010658) < 1e-4


class TestVtk:
    def test_legacy_writer(self, tmp_path):
        g = _filled()
        g.nprop = [i % 7 for i in range(g.nn)]
        p = str(tmp_path / "mesh.vtk")
        write_vtk_legacy(g, p, ev=[(1.0, 2.0)] * g.ne)
        text = open(p).read()
        assert "DATASET UNSTRUCTURED_GRID" in text
        assert f"POINTS {g.nn}" in text
        assert f"CELLS {g.ne}" in text
        assert "VECTORS" in text


class TestQuiver:
    def test_no_matplotlib_no_crash(self, tmp_path):
        g = _filled()
        try:
            out = write_quiver_png(g, [(1.0, 0.0)] * g.ne,
                                   str(tmp_path / "q.png"))
        except ModuleNotFoundError:
            out = False
        # returns True (or raises) or False; either is acceptable here
        assert out in (True, False)
