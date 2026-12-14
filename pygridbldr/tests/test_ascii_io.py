"""Tests for gridbldr.core.ascii_io (ascii-grid family, .imp, nprop)."""
import os

import pytest

from gridbldr.core.grid import Grid, AreaProperties
from gridbldr.core import ascii_io, iofmt

from conftest import build_square, build_multi, DEMO


class TestImpImport:
    def test_read_real_demo(self):
        """demo/agrid.imp packs 2 records per line (Fortran
        list-directed) - the token-stream reader must cope with it."""
        g = ascii_io.import_imp_file(os.path.join(DEMO, "agrid.imp"))
        assert g.nn == 552
        assert g.ne == 1026
        assert g.title[0] == "EXAMPLE 2-D PLAN GRID"
        # spot-check known coordinates from the first line
        assert abs(g.x[0] - 842.5) < 1e-9
        assert abs(g.y[0] - 0.0) < 1e-9
        assert abs(g.x[1] - 790.0) < 1e-9
        # last element connectivity
        assert g.in_[-1][0] != g.in_[-1][1]

    def test_roundtrip_mini(self, tmp_path):
        g = Grid()
        g.title[0] = "Two-Element Mini Grid"
        g.add_node(0.0, 0.0)
        g.add_node(1.0, 0.0)
        g.add_node(0.0, 1.0)
        g.add_node(1.0, 1.0)
        g.add_element(1, 2, 3)
        g.add_element(2, 4, 3)
        p = tmp_path / "mini.imp"
        with open(p, "w") as f:
            f.write(g.title[0] + "\n")
            f.write(f" {g.nn} {g.ne}\n")
            for i in range(g.nn):
                f.write(f" {i+1} {g.x[i]} {g.y[i]}\n")
            for ie, e in enumerate(g.in_, start=1):
                f.write(f" {ie} {e[0]} {e[1]} {e[2]}\n")
        g2 = ascii_io.import_imp_file(str(p))
        assert g2.nn == 4 and g2.ne == 2
        assert g2.x == g.x and g2.y == g.y
        assert g2.in_ == g.in_


class TestAsciiRoundTrip:
    def _as_is(self, g, tmp_path):
        prefix = str(tmp_path / "mygrid")
        files = ascii_io.save_all_ascii(g, prefix)
        for f in files:
            assert os.path.exists(f)
        g2 = ascii_io.import_all_ascii(prefix)
        return g2, files

    def test_square(self, tmp_path):
        from gridbldr.core.generator import generate
        g = build_square(elength=400.0)
        generate(g, engine="advancing_front", progress=lambda p, m: None)
        g.node_flag[0] = (1 << iofmt.OUT_BNDY) | (1 << iofmt.ANY_BNDY)
        g.bc_1[0] = 3.5
        g.bc_2[1] = 1.25
        g.elem_flag = [0] * g.ne
        g.seg_flag = [0] * len(g.edge_segments())
        g2, files = self._as_is(g, tmp_path)
        try:
            assert g2.nn == g.nn and g2.ne == g.ne
            assert g2.x == g.x and g2.y == g.y
            assert g2.in_ == g.in_
            assert g2.el_area == g.el_area
            assert g2.node_flag[:10] == g.node_flag[:10]
            assert abs(g2.bc_1[0] - 3.5) < 1e-9
            assert abs(g2.bc_2[1] - 1.25) < 1e-9
            assert g2.obn == g.obn
            for a in range(1, g.area + 1):
                assert g2.bn[a - 1] == g.bn[a - 1]
                if g.bs and a <= len(g.bs):
                    assert g2.bs[a - 1] == g.bs[a - 1]
        finally:
            for f in files:
                os.remove(f)

    def test_read_real_demo(self, tmp_path):
        """Round-trip the full bnds demo grid through the ascii family."""
        g = iofmt.read_grid_binary(os.path.join(DEMO, "bnds"))
        prefix = str(tmp_path / "bnds_rt")
        files = ascii_io.save_all_ascii(g, prefix)
        g2 = ascii_io.import_all_ascii(prefix)
        try:
            assert g2.nn == g.nn and g2.ne == g.ne
            assert g2.x == g.x and g2.y == g.y
            assert g2.in_ == g.in_
            assert g2.el_area == g.el_area
            assert g2.node_flag == g.node_flag
            assert g2.obn == g.obn
            for a in range(1, g.area + 1):
                assert g2.bn[a - 1] == g.bn[a - 1]
                if g.bs and a <= len(g.bs):
                    assert g2.bs[a - 1] == g.bs[a - 1]
        finally:
            for f in files:
                os.remove(f)


class TestNpropEprop:
    def _square_with_elements(self):
        from gridbldr.core.generator import generate
        g = build_square(elength=400.0)
        generate(g, engine="advancing_front", progress=lambda p, m: None)
        return g

    def test_nprop_ascii(self, tmp_path):
        g = self._square_with_elements()
        g.nprop = [float(i % 17) * 1.5 for i in range(g.nn)]
        p = str(tmp_path / "test.nprop")
        ascii_io.save_nprop_ascii(g, p)
        g2 = self._square_with_elements()
        name = ascii_io.read_nprop_ascii(g2, p)
        assert name == "nprop"
        assert g2.nprop == g.nprop

    def test_nprop_binary(self, tmp_path):
        g = self._square_with_elements()
        g.nprop = [float(i % 17) * 1.5 for i in range(g.nn)]
        p = str(tmp_path / "test.npropb")
        ascii_io.save_nprop_binary(g, p)
        g2 = self._square_with_elements()
        name = ascii_io.read_nprop_binary(g2, p)
        assert name == "nprop"
        assert all(abs(a - b) < 1e-3 for a, b in zip(g2.nprop, g.nprop))

    def test_nprop_real_demo(self):
        """The demo nprop file stores float32 values for a 924-node grid."""
        grid = Grid()
        for i in range(924):
            grid.add_node(float(i), 0.0)
        name = ascii_io.read_nprop_binary(
            grid, os.path.join(DEMO, "mydata",
                               "mygrid.nprop.flow2d head solution"))
        assert name == "Heads at steady-state"
        assert len(grid.nprop) == 924
        assert abs(grid.nprop[0] - 190.0087) < 1e-3
        assert abs(min(grid.nprop) - 90.0) < 1e-3

    def test_eprop_ascii(self, tmp_path):
        g = self._square_with_elements()
        g.eprop = [float(i % 5) * 2.0 for i in range(g.ne)]
        p = str(tmp_path / "test.eprop")
        ascii_io.save_eprop_ascii(g, p)
        g2 = self._square_with_elements()
        name = ascii_io.read_eprop_ascii(g2, p)
        assert name == "eprop"
        assert g2.eprop == g.eprop

    def test_eprop_binary(self, tmp_path):
        g = self._square_with_elements()
        g.eprop = [float(i % 5) * 2.0 for i in range(g.ne)]
        p = str(tmp_path / "test.epropb")
        ascii_io.save_eprop_binary(g, p)
        g2 = self._square_with_elements()
        name = ascii_io.read_eprop_binary(g2, p)
        assert name == "eprop"
        assert all(abs(a - b) < 1e-3 for a, b in zip(g2.eprop, g.eprop))


class TestNch:
    def _square_with_elements(self):
        from gridbldr.core.generator import generate
        g = build_square(elength=400.0)
        generate(g, engine="advancing_front", progress=lambda p, m: None)
        return g

    def _mark(self, g):
        for i in range(0, g.nn, 10):
            g.node_flag[i] |= 1 << iofmt.CHOSEN
        return g

    def test_ascii(self, tmp_path):
        g = self._mark(self._square_with_elements())
        p = str(tmp_path / "test.nch")
        ascii_io.save_nch_ascii(g, p)
        g2 = self._square_with_elements()
        name = ascii_io.read_nch_ascii(g2, p)
        assert name == "chosen"
        for i in range(g.nn):
            a = bool(g.node_flag[i] & (1 << iofmt.CHOSEN))
            b = bool(g2.node_flag[i] & (1 << iofmt.CHOSEN))
            assert a == b

    def test_binary(self, tmp_path):
        g = self._mark(self._square_with_elements())
        p = str(tmp_path / "test.nchb")
        ascii_io.save_nch_binary(g, p)
        g2 = self._square_with_elements()
        name = ascii_io.read_nch_binary(g2, p)
        assert name == "chosen"
        for i in range(g.nn):
            a = bool(g.node_flag[i] & (1 << iofmt.CHOSEN))
            b = bool(g2.node_flag[i] & (1 << iofmt.CHOSEN))
            assert a == b


class TestGmsScalar:
    def _square_with_elements(self):
        from gridbldr.core.generator import generate
        g = build_square(elength=400.0)
        generate(g, engine="advancing_front", progress=lambda p, m: None)
        return g

    def test_roundtrip(self, tmp_path):
        g = self._square_with_elements()
        g.nprop = [float(i % 11) * 0.75 - 2.0 for i in range(g.nn)]
        name = "elevation"
        path = ascii_io.gms_scalar_path(str(tmp_path / "mygrid"), name)
        ascii_io.save_nprop_gms_scalar(g, path, name=name)
        # matches the Fortran filename convention
        assert path.endswith(
            f".nprop_to_gms_scalar.{name}.scl")
        g2 = self._square_with_elements()
        got = ascii_io.read_gms_scalar(g2, path)
        assert got == name
        assert len(g2.nprop) == g.nn
        assert g2.nprop == pytest.approx(g.nprop)

    def test_read_real_gms_format_file(self, tmp_path):
        """Parses GMS-style .scl files as produced by other tools
        (header lines may use different formatting than the writer)."""
        g = self._square_with_elements()
        p = tmp_path / "test.scl"
        # values written D-style, header with extra spacing
        with open(p, "w") as f:
            f.write("DATASET\n")
            f.write("OBJTYPE mesh2d\n")
            f.write("BEGSCL\n")
            f.write(f"  ND {g.nn}\n")
            f.write("NAME z-bot\n")
            f.write("TS  1.0    0.00\n")
            for i in range(g.nn):
                f.write(format(float(i) * 1.25, ".12E") + "\n")
            f.write("ENDDS\n")
        name = ascii_io.read_gms_scalar(g, p)
        assert name == "z-bot"
        assert g.nprop == pytest.approx([float(i) * 1.25 for i in range(g.nn)])

    def test_rejects_non_dataset(self, tmp_path):
        g = self._square_with_elements()
        p = tmp_path / "bad.scl"
        p.write_text("BEGSCL\nND 3\n")
        with pytest.raises(ValueError):
            ascii_io.read_gms_scalar(g, str(p))


class TestElevationFromNodeList:
    def test_reads_csv_pairs(self, tmp_path):
        g = build_square(elength=400.0)
        p = tmp_path / "bed.csv"
        p.write_text("nodeID,BEDelevation\n"
                     "1 10.0\n"
                     "2 20.0\n"
                     "3 30.0\n")
        n = ascii_io.elevation_from_node_list(g, str(p))
        assert n == 3
        # nprop was created and the first three nodes got elevations
        assert len(g.nprop) == g.nn
        assert g.nprop[0] == 10.0
        assert g.nprop[1] == 20.0
        assert g.nprop[2] == 30.0

    def test_skips_nonpositive_node_ids(self, tmp_path):
        g = build_square(elength=400.0)
        p = tmp_path / "bed.csv"
        p.write_text("nodeID,BEDelevation\n"
                     "-1 5.0\n"
                     "0 6.0\n"
                     "1 7.0\n")
        n = ascii_io.elevation_from_node_list(g, str(p))
        assert n == 1
        assert g.nprop[0] == 7.0

    def test_skips_malformed_rows(self, tmp_path):
        g = build_square(elength=400.0)
        p = tmp_path / "bed.csv"
        p.write_text("nodeID,BEDelevation\n"
                     "1 10.0\n"
                     "oops\n"
                     "2 20.0\n")
        n = ascii_io.elevation_from_node_list(g, str(p))
        assert n == 2
        assert g.nprop[1] == 20.0

    def test_missing_file_raises(self, tmp_path):
        g = build_square(elength=400.0)
        with pytest.raises(OSError):
            ascii_io.elevation_from_node_list(g, str(tmp_path / "none.csv"))
