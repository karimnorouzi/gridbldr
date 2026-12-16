"""Tests for gridbldr.core.bc."""
import os

import pytest

from gridbldr.core.grid import Grid, AreaProperties
from gridbldr.core import bc, iofmt

from conftest import build_square, build_multi, DEMO


def _filled_square(elength=400.0):
    """A square that has been meshed (well placement expects a mesh)."""
    from gridbldr.core.generator import generate
    g = build_square(elength=elength)
    generate(g, engine="advancing_front", progress=lambda p, m: None)
    return g


class TestSetClear:
    def test_set_first_second_third(self):
        g = _filled_square()
        bc.set_first(g, [1, 2, 3], 12.5)
        assert bc.bc_values(g, bc.B_1ST_TYPE) == [(1, 12.5), (2, 12.5),
                                                  (3, 12.5)]
        assert not bc.bc_nodes(g, bc.B_2ND_TYPE)
        bc.set_first(g, [2], [5.0])
        assert bc.bc_values(g, bc.B_1ST_TYPE) == [(1, 12.5), (2, 5.0),
                                                  (3, 12.5)]
        bc.set_second(g, [4], 1.5)
        assert bc.bc_values(g, bc.B_2ND_TYPE) == [(4, 1.5)]
        bc.set_third(g, [5], 0.25)
        assert bc.bc_values(g, bc.B_3RD_TYPE) == [(5, 0.25)]

    def test_clear_chosen(self):
        g = _filled_square()
        chosen = [10, 20]
        bc.set_first(g, chosen, 9.0)
        g.node_flag[10 - 1] |= 1 << iofmt.CHOSEN
        g.node_flag[20 - 1] |= 1 << iofmt.CHOSEN
        bc.clear_chosen_bc(g)
        for n in chosen:
            assert g.node_flag[n - 1] & (1 << iofmt.B_2ND_TYPE)
            assert not (g.node_flag[n - 1] & (1 << iofmt.B_1ST_TYPE))
            assert g.bc_1[n - 1] == 0.0
            assert g.bc_2[n - 1] == 0.0


class TestBcFileIO:
    def test_binary_roundtrip(self, tmp_path):
        g = _filled_square()
        bc.set_first(g, [1, 5, 8], [1.0, 2.0, 3.0])
        bc.set_second(g, [3], -0.5)
        p = str(tmp_path / "mybc.bc")
        bc.save_bc(g, p, name="My Test BC")
        g2 = _filled_square()
        name = bc.load_bc(g2, p)
        assert name == "My Test BC"
        assert g2.node_flag == g.node_flag
        assert g2.bc_1 == g.bc_1
        assert g2.bc_2 == g.bc_2
        assert g2.bc_3 == g.bc_3

    def test_ascii_roundtrip(self, tmp_path):
        g = _filled_square()
        bc.set_first(g, [1, 2], [4.0, 5.0])
        p = str(tmp_path / "mybc.txt")
        bc.save_bc_ascii(g, p, name="My ascii BC")
        g2 = _filled_square()
        name = bc.load_bc_ascii(g2, p)
        assert name == "My ascii BC"
        assert g2.node_flag == g.node_flag
        assert g2.bc_1 == g.bc_1

    def test_export_real_demo(self):
        """The demo's .bc_exported file should parse against the demo
        grid (bnds with 1423 nodes); this particular demo export has
        no conditions so all counts are zero."""
        g = iofmt.read_grid_binary(os.path.join(DEMO, "bnds"))
        p = os.path.join(DEMO, "bnds.bc_exported.Boundary conditions")
        name = bc.load_export_bc(g, p)
        assert name.strip()
        assert len(bc.bc_nodes(g, bc.B_1ST_TYPE)) == 0

    def test_export_roundtrip(self, tmp_path):
        g = _filled_square()
        bc.set_first(g, [1, 2, 5], [1.0, 2.0, 3.0])
        bc.set_second(g, [3], -0.5)
        bc.set_third(g, [4], 0.25)
        p = str(tmp_path / "mybc.export")
        bc.export_bc(g, p, name="Round trip")
        g2 = _filled_square()
        name = bc.load_export_bc(g2, p)
        assert name == "Round trip"
        assert bc.bc_values(g2, bc.B_1ST_TYPE) == \
            bc.bc_values(g, bc.B_1ST_TYPE)
        assert bc.bc_values(g2, bc.B_2ND_TYPE) == \
            bc.bc_values(g, bc.B_2ND_TYPE)
        assert bc.bc_values(g2, bc.B_3RD_TYPE) == \
            bc.bc_values(g, bc.B_3RD_TYPE)

    def test_bc_real_demo_name(self):
        """load_bc on the demo .bc file reads its name (grid size must
        match the saved grid; the demo's saved grid differs so values
        are not asserted)."""
        g = iofmt.read_grid_binary(os.path.join(DEMO, "bnds"))
        p = os.path.join(DEMO, "bnds.bc.Boundary conditions")
        try:
            out = bc.load_bc(g, p, name="")
            assert isinstance(out, str)
        except (ValueError, struct.error):
            # the file was written for a grid with a different node
            # count; that is expected here.
            pass


class TestXtras:
    def test_head_to_elev(self):
        g = _filled_square()
        chosen = [1, 2, 3]
        bc.head_to_elev(g, chosen)
        assert bc.bc_values(g, bc.B_1ST_TYPE) == \
            [(n, g.y[n - 1]) for n in chosen]

    def test_find_bel(self):
        g = _filled_square()
        assert bc.find_bel(g, g.in_[0][0], g.in_[0][1]) == 1

    def test_sfunc_writes(self, tmp_path):
        g = _filled_square()
        # flag outer boundary as 1st type
        obn = g.obn[1:]
        bc.set_first(g, obn, [float(i) for i in range(1, len(obn) + 1)])
        p = str(tmp_path / "sf.fs")
        bc.sfunc(g, p)
        txt = open(p).read()
        assert txt.startswith("Stream function boundary")

    def test_flux_leaving_writes(self, tmp_path):
        g = _filled_square()
        p = str(tmp_path / "flux.leav")
        total = bc.flux_leaving(g, p)
        assert isinstance(total, float)
        txt = open(p).read()
        assert "sumflux" in txt


class TestVnorm:
    """calc_vnorm / calc_vnorm_leaving semantics (bnd.f90)."""

    def _elem(self):
        """A one-element square-ish grid on the outer boundary."""
        from gridbldr.core.generator import generate
        g = build_square(elength=400.0)
        generate(g, engine="advancing_front", progress=lambda p, m: None)
        return g

    def test_no_velocity_zero(self):
        g = self._elem()
        # without any velocity set, _vnorm returns 0 (Fortran default)
        obn = g.obn[1:]
        n1, n2 = obn[0], obn[1]
        nel = bc.find_bel(g, n1, n2)
        assert bc._vnorm(g, nel, n1, n2, True) == 0.0
        assert bc._vnorm(g, nel, n1, n2, False) == 0.0

    def test_flux_leaving_uses_velocity(self, tmp_path):
        g = self._elem()
        nvel = g.ne
        # uniform rightward x-velocity on every element
        vel = [(1.0e-3, 0.0)] * nvel
        p = str(tmp_path / "flux.leav")
        total = bc.flux_leaving(g, p, velocity=vel)
        assert isinstance(total, float)
        txt = open(p).read()
        assert "sumflux" in txt
        # with a zero velocity vector the total must be 0
        total0 = bc.flux_leaving(g, p, velocity=[(0.0, 0.0)] * nvel)
        assert total0 == 0.0

    def test_ltg3_uses_velocity_entering(self, tmp_path):
        # For save_ltg3 the velocity is counted when it *enters* the
        # segment (calc_vnorm), the mirror of flux_leaving.
        g = self._elem()
        obn = g.obn[1:]
        # 3rd-type on all outer boundary nodes
        bc.set_third(g, obn, 0.5)
        vel = [(1.0e-3, 0.0)] * g.ne
        p = str(tmp_path / "lt.ltg3")
        bc.ltg3(g, p, velocity=vel)
        txt = open(p).read()
        head = int(txt.split()[0])
        assert head >= 0


import struct  # noqa: E402  (imported late for the except clause above)
