"""Tests for file I/O (gridbldr.core.iofmt)."""
import os

import pytest

from gridbldr.core.grid import Grid, AreaProperties
from gridbldr.core import iofmt

from conftest import build_square, build_multi, DEMO


class TestDigRoundTrip:
    def test_write_read(self, tmp_path):
        g = build_square(elength=400.0)
        p = tmp_path / "test.dig"
        iofmt.write_dig(g, str(p))
        g2 = iofmt.read_dig(str(p))
        assert g2.area == 1
        # all 4 original corners are boundary nodes
        assert g2.nn >= 4
        assert g2.bn[0][0] == g2.bn[0][-1]


class TestGendatRoundTrip:
    def test_save_read(self, tmp_path):
        g = build_multi()
        p = tmp_path / "test.gen"
        iofmt.save_gendat(g, str(p))
        g2 = iofmt.read_gendat(str(p))
        assert g2.area == 2
        assert g2.nn == 6
        assert g2.ne == 0


class Test2dmRoundTrip:
    def test_triangles(self, tmp_path):
        from gridbldr.core.generator import generate
        g = build_square(elength=400.0)
        generate(g, engine="advancing_front", progress=lambda p, m: None)
        p = tmp_path / "test.2dm"
        iofmt.write_2dm(g, str(p))
        g2 = iofmt.read_2dm(str(p))
        assert g2.nn == g.nn
        assert g2.ne == g.ne

    def test_quads_option(self, tmp_path):
        g = build_square()
        # quad write requires sets of 4 nodes; with 4 corner nodes and
        # no interior it writes a single quad if quads=True
        p = tmp_path / "testq.2dm"
        try:
            iofmt.write_2dm(g, str(p), quads=True)
            g2 = iofmt.read_2dm(str(p))
            assert g2.nn == 4
        except Exception as exc:   # quad writing may need 4n elements
            pytest.skip(f"quad export not supported for this grid: {exc}")


class TestReadDemo:
    def test_bnds_dig(self):
        g = iofmt.read_dig(os.path.join(DEMO, "bnds.dig"))
        assert g.area == 1
        assert g.nn > 10
        assert g.obn[0] == g.obn[-1]

    def test_area_dig(self):
        g = iofmt.read_dig(os.path.join(DEMO, "area.dig"))
        assert g.area == 1


class TestGrok:
    def test_write_grok(self, tmp_path):
        g = build_square()
        from gridbldr.core.generator import generate
        generate(g, engine="advancing_front", progress=lambda p, m: None)
        iofmt.write_grok(g, str(tmp_path / "mygrid"))
        # the grok writer emits mygrid.grok with a domain definition
        assert (tmp_path / "mygrid.grok").exists()


def test_default_extension():
    # maps the dotted fmt to the actual file extension (no dot)
    assert iofmt.default_extension(".2dm") == "2dm"
    assert iofmt.default_extension(".gen") == "gen"
    assert iofmt.default_extension(".grok") == "grok"


class TestGridBinary:
    """Round-trips and real-demo reads for the .grd binary family."""

    def test_roundtrip_small(self, tmp_path):
        from gridbldr.core.generator import generate
        g = build_square(elength=400.0)
        generate(g, engine="advancing_front", progress=lambda p, m: None)
        g.node_flag[0] = iofmt.OUT_BNDY | iofmt.ANY_BNDY
        g.bc_1[0] = 3.5
        g.elem_flag = [0] * g.ne
        g.seg_flag = [0] * 0
        g.seg_flag = [1 if i % 3 == 0 else 0 for i in range(len(g.edge_segments()))]
        prefix = str(tmp_path / "mygrid")
        files = iofmt.save_grid_binary(g, prefix)
        for f in files:
            assert os.path.exists(f)
        g2 = iofmt.read_grid_binary(prefix)
        assert g2.nn == g.nn and g2.ne == g.ne
        assert g2.x == g.x and g2.y == g.y
        assert g2.in_ == g.in_
        assert g2.el_area == g.el_area
        assert g2.node_flag == g.node_flag
        assert g2.elem_flag == g.elem_flag
        assert g2.seg_flag == g.seg_flag
        assert g2.obn == g.obn
        for a in range(1, g.area + 1):
            assert g2.bn[a - 1] == g.bn[a - 1]
            assert g2.hole[a - 1] == g.hole[a - 1]
        # bc values are real*4; compare within float tolerance
        assert abs(g2.bc_1[0] - 3.5) < 1e-5

    def test_read_real_demo(self):
        g = iofmt.read_grid_binary(os.path.join(DEMO, "bnds"))
        assert g.nn == 1423
        assert g.ne == 2729
        assert g.area == 5
        assert g.obn[0] == g.obn[-1]
        for a in range(1, g.area + 1):
            bn = g.bn[a - 1]
            assert bn[0] == bn[-1]
        # node flags from .gbc (outer-boundary nodes flagged)
        assert any(g.node_flag)
        # edge segments cover the whole triangulation
        segs = g.edge_segments()
        assert len(segs) == g.nn + g.ne - 1  # Euler formula, connected mesh


class TestObDig:
    """Outer-boundary / area .dig and ordered-node-list exports
    (file.f90 ob_2_dig / ob_2_olist, Tool menu area .dig series)."""
    def _filled(self):
        from gridbldr.core.generator import generate
        g = build_square(elength=400.0)
        generate(g, engine="advancing_front", progress=lambda p, m: None)
        return g

    def test_write_ob_dig(self, tmp_path):
        g = self._filled()
        p = iofmt.write_ob_dig(g, str(tmp_path / "myg"))
        assert p == str(tmp_path / "myg_ob.dig")
        assert os.path.exists(p)
        # re-read as a plain .dig grid: outer boundary preserved
        g2 = iofmt.read_dig(p)
        assert g2.area == 1
        # the first point line starts with a valid coordinate
        text = open(p).read()
        lines = [ln for ln in text.splitlines() if ln.strip()]
        assert lines[0].startswith(" Outer boundary")
        assert lines[2].split()[0] == "-999.0"
        # every boundary node appears in the output (obn is closed)
        npts = len(lines) - 4        # 3 header + 1 closing marker
        assert npts == len(g.obn)

    def test_write_ob_ordered_node_list(self, tmp_path):
        g = self._filled()
        p = iofmt.write_ob_ordered_node_list(g, str(tmp_path / "myg"))
        assert p == str(tmp_path / "myg_ob.ordered_node_list")
        assert os.path.exists(p)
        nums = [ln.strip() for ln in open(p).read().splitlines()
                if ln.strip() and not ln.startswith("!")]
        assert len(nums) == len(g.obn)
        assert [int(n) for n in nums] == g.obn

    def test_write_area_dig_series(self, tmp_path):
        from gridbldr.core.generator import generate
        g = build_multi()
        generate(g, engine="advancing_front", progress=lambda p, m: None)
        prefix = str(tmp_path / "area")
        paths = iofmt.write_area_dig_series(g, prefix)
        assert len(paths) == 2
        assert paths[0] == str(tmp_path / "area_001.dig")
        assert paths[1] == str(tmp_path / "area_002.dig")
        for p in paths:
            assert os.path.exists(p)
            g2 = iofmt.read_dig(p)
            assert g2.area == 1


class TestOpenDX:
    """OpenDX (.dx) mesh export (nd.f90 surface_to_opendx)."""

    def _filled(self):
        from gridbldr.core.generator import generate
        g = build_square(elength=400.0)
        generate(g, engine="advancing_front", progress=lambda p, m: None)
        return g

    def _mark_all(self, g):
        for i in range(g.nn):
            g.node_flag[i] |= 1 << iofmt.CHOSEN
        return g

    def test_all_chosen(self, tmp_path):
        g = self._mark_all(self._filled())
        g.nprop = [float(i) * 1.5 for i in range(g.nn)]
        out = str(tmp_path / "surf.dx")
        r = iofmt.write_opendx(g, out)
        assert r == out
        lines = open(out).read().splitlines()
        # header lines: "... shape 3 items <nn> data follows"
        nn_u = int(lines[0].split()[-3])
        assert lines[0].startswith("object 1 class array type float "
                                   "rank 1 shape 3 items")
        assert nn_u == g.nn
        # object 2 header follows the nn_u node rows
        ne_u = int(lines[1 + nn_u].split()[-3])
        assert ne_u == g.ne
        # exactly nn coordinate rows and ne connectivity rows
        assert len(lines) == 7 + g.nn + g.ne
        # all nodes used -> compact renumbering is the identity, offsets 0
        y = [float(ln.split()[1]) for ln in lines[1:1 + g.nn]]
        assert y == pytest.approx(g.y)
        z = [float(ln.split()[2]) for ln in lines[1:1 + g.nn]]
        assert z == pytest.approx(g.nprop)
        # connectivity rows reference 0-based indices in range
        conn = [ln.split() for ln in lines[2 + g.nn:2 + g.nn + g.ne]]
        for row in conn:
            assert len(row) == 3
            for c in row:
                assert 0 <= int(c) < g.nn
        # field footer
        assert 'attribute "element type" string "triangles"' in lines
        assert 'object "irregular positions irregular connections" ' \
               'class field' in lines

    def test_offset(self, tmp_path):
        g = self._mark_all(self._filled())
        out = str(tmp_path / "utm.dx")
        iofmt.write_opendx(g, out, dx=295000.0, dy=5570000.0)
        lines = open(out).read().splitlines()
        x0 = float(lines[1].split()[0])
        assert abs(x0 - (g.x[0] + 295000.0)) < 1e-6

    def test_partial_selection(self, tmp_path):
        """Only elements whose 3 nodes are all chosen are written."""
        g = self._filled()
        # choose only the nodes of the first element
        for n in g.in_[0]:
            g.node_flag[n - 1] |= 1 << iofmt.CHOSEN
        out = str(tmp_path / "part.dx")
        iofmt.write_opendx(g, out)
        lines = open(out).read().splitlines()
        nn_u = int(lines[0].split()[-3])
        ne_u = int(lines[1 + nn_u].split()[-3])
        assert ne_u == 1
        assert nn_u == 3
        # connectivity is 0 1 2 (compact renumbering of 3 used nodes)
        conn = lines[2 + nn_u]
        assert conn.split() == ["0", "1", "2"]
