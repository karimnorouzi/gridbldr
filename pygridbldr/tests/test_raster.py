"""Tests for gridbldr.core.raster (.asc and .e00 raster I/O)."""
import os

import pytest

from gridbldr.core.raster import Raster


class TestAsc:
    def test_roundtrip(self, tmp_path):
        r = Raster(name="demo")
        r.ncols, r.nrows = 3, 2
        r.xll, r.yll = 10.0, 20.0
        r.cellsize = 5.0
        r.nodata = -999.0
        r.data = [[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]]
        p = str(tmp_path / "r.asc")
        r.save(p)
        r2 = Raster.load(p)
        assert r2.ncols == 3 and r2.nrows == 2
        assert r2.data == r.data
        assert r2.xll == 10.0 and r2.yll == 20.0
        assert r2.cellsize == 5.0

    def test_cell_center_top_row(self):
        r = Raster()
        r.ncols, r.nrows = 2, 2
        r.xll, r.yll = 0.0, 0.0
        r.cellsize = 10.0
        # top row centre: y = ymax - 5 = 15
        assert r.cell_center(0, 0) == (5.0, 15.0)
        assert r.cell_center(1, 1) == (15.0, 5.0)


class TestE00:
    def test_roundtrip(self, tmp_path):
        r = Raster(name="my raster")
        r.ncols, r.nrows = 3, 2
        r.xll, r.yll = 100.0, 200.0
        r.cellsize = 12.5
        r.nodata = -999.0
        r.data = [[1.5, 2.5, 3.5], [4.5, 5.5, 6.5]]
        p = str(tmp_path / "r.e00")
        r.save_e00(p)
        r2 = Raster.load_e00(p)
        assert r2.name == "my raster"
        assert r2.ncols == 3 and r2.nrows == 2
        assert r2.data == r.data
        assert abs(r2.xll - 100.0) < 1e-9
        assert abs(r2.yll - 200.0) < 1e-9
        assert abs(r2.cellsize - 12.5) < 1e-9

    def test_load_missing_values_raises(self, tmp_path):
        p = str(tmp_path / "bad.e00")
        with open(p, "w") as f:
            f.write("bad\nlabel\n2 2 0 -999\n1 1\n0 0\n2 2\n1 2 3\n")
        with pytest.raises(ValueError):
            Raster.load_e00(p)
