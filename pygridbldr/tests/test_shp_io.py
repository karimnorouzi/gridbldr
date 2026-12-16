"""Tests for GIS shapefile import (gridbldr.core.shp_io).

Covers converting GeoPandas polygon / line features into the internal
GRID BUILDER data model:

* boundary polygon(s)   -> area 1 outer boundary + holes / internal
                           area boundaries
* stream polylines       -> cut lines (internal mesh refinement)
* CRS reprojection to a local UTM
* full boundary+stream workflow with mesh generation
"""
import math

import pytest

shp_io = pytest.importorskip("gridbldr.core.shp_io")
gpd = pytest.importorskip("geopandas")

from shapely.geometry import Polygon, LineString, MultiPolygon  # noqa: E402

from gridbldr.core.grid import Grid  # noqa: E402
from gridbldr.core.generator import generate  # noqa: E402


def _poly_boundary(nholes=0):
    """A 5000x5000 outer square (+ optionally a square hole)."""
    rings = []
    if nholes:
        rings = [[(1000, 1000), (1000, 4000), (4000, 4000), (4000, 1000)]]
    return Polygon([(0, 0), (5000, 0), (5000, 5000), (0, 5000)], rings)


# ----------------------------------------------------------------------
# CRS handling
# ----------------------------------------------------------------------
class TestCrs:
    def test_pick_utm_epsg(self):
        # Ottawa ~ (45, -75) -> zone 18N => 32618
        assert shp_io._pick_utm_epsg(-75, 45) == 32618
        # southern hemisphere
        assert shp_io._pick_utm_epsg(150, -33) == 32756

    def test_geographic_reprojects(self):
        # a small square around Ottawa in lon/lat
        p = Polygon([(-75.1, 45.2), (-75.0, 45.2),
                     (-75.0, 45.3), (-75.1, 45.3)])
        bd = gpd.GeoDataFrame({"n": [1]}, geometry=[p], crs="EPSG:4326")
        grid, epsg = shp_io.boundary_to_grid(bd)
        assert epsg == 32618
        # coordinates should now be in metres (large values, not degrees)
        assert abs(grid.xmax - grid.xmin) > 100.0
        assert abs(grid.ymax - grid.ymin) > 1000.0

    def test_projected_kept(self):
        p = Polygon([(0, 0), (1000, 0), (1000, 1000), (0, 1000)])
        bd = gpd.GeoDataFrame({"n": [1]}, geometry=[p], crs="EPSG:32618")
        grid, epsg = shp_io.boundary_to_grid(bd, target_epsg=32618)
        assert epsg == 32618
        assert grid.xmax == pytest.approx(1000.0)

    def test_target_epsg_override(self):
        p = Polygon([(-75.1, 45.2), (-75.0, 45.2),
                     (-75.0, 45.3), (-75.1, 45.3)])
        bd = gpd.GeoDataFrame({"n": [1]}, geometry=[p], crs="EPSG:4326")
        grid, epsg = shp_io.boundary_to_grid(bd, target_epsg=32619)
        assert epsg == 32619


# ----------------------------------------------------------------------
# boundary_to_grid
# ----------------------------------------------------------------------
class TestBoundaryToGrid:
    def test_single_polygon(self):
        bd = gpd.GeoDataFrame({"n": [1]},
                              geometry=[_poly_boundary()],
                              crs="EPSG:32618")
        grid, epsg = shp_io.boundary_to_grid(bd, elength=300.0)
        assert isinstance(grid, Grid)
        assert grid.nn == 4
        assert grid.area == 1
        assert grid.hole == [False]
        assert grid.elength[0] == pytest.approx(300.0)
        # closed outer boundary
        assert grid.obn[0] == grid.obn[-1]
        assert grid.bn[0][0] == grid.bn[0][-1]

    def test_holed_polygon_makes_hole_area(self):
        bd = gpd.GeoDataFrame({"n": [1]},
                              geometry=[_poly_boundary(nholes=1)],
                              crs="EPSG:32618")
        grid, _ = shp_io.boundary_to_grid(bd)
        assert grid.area == 2
        assert grid.hole == [False, True]
        # hole ring runs clockwise (negative shoelace)
        hole = grid.bn[1][:-1]
        s = 0.0
        for i in range(len(hole)):
            x1, y1 = grid.x[hole[i] - 1], grid.y[hole[i] - 1]
            x2, y2 = grid.x[hole[(i + 1) % len(hole)] - 1], \
                grid.y[hole[(i + 1) % len(hole)] - 1]
            s += x1 * y2 - x2 * y1
        assert s < 0

    def test_multi_polygon_internal_area(self):
        outer = Polygon([(0, 0), (5000, 0), (5000, 5000), (0, 5000)])
        inner = Polygon([(1000, 1000), (1000, 2000), (2000, 2000)])
        bd = gpd.GeoDataFrame({"n": [1, 2]},
                              geometry=[outer, inner],
                              crs="EPSG:32618")
        grid, _ = shp_io.boundary_to_grid(bd)
        assert grid.area == 2
        assert grid.hole == [False, False]

    def test_empty_raises(self):
        bd = gpd.GeoDataFrame({"n": []}, geometry=[],
                              crs="EPSG:32618")
        with pytest.raises(ValueError):
            shp_io.boundary_to_grid(bd)

    def test_generate_annulus(self):
        bd = gpd.GeoDataFrame({"n": [1]},
                              geometry=[_poly_boundary(nholes=1)],
                              crs="EPSG:32618")
        grid, _ = shp_io.boundary_to_grid(bd, elength=400.0)
        g2 = generate(grid, engine="advancing_front",
                      progress=lambda p, m: None)
        assert g2.ne > 0
        assert g2.hole == [False, True]


# ----------------------------------------------------------------------
# stream_to_cuts / build_with_stream
# ----------------------------------------------------------------------
class TestStream:
    def test_line_to_cut(self):
        s = LineString([(500, 100), (2500, 2500), (4500, 4800)])
        sdf = gpd.GeoDataFrame({"n": [1]}, geometry=[s], crs="EPSG:32618")
        lines, _ = shp_io.stream_to_cuts(sdf)
        assert len(lines) == 1
        assert len(lines[0]) == 3

    def test_multiline_split(self):
        m = MultiPolygon  # noqa: F841  (imported for clarity below)
        from shapely.geometry import MultiLineString
        ml = MultiLineString([[(0, 0), (10, 10)], [(20, 20), (30, 30)]])
        sdf = gpd.GeoDataFrame({"n": [1]}, geometry=[ml], crs="EPSG:32618")
        lines, _ = shp_io.stream_to_cuts(sdf)
        assert len(lines) == 2

    def test_full_workflow(self):
        bd = gpd.GeoDataFrame({"n": [1]},
                              geometry=[_poly_boundary()],
                              crs="EPSG:32618")
        s = LineString([(500, 100), (4500, 4800)])
        sdf = gpd.GeoDataFrame({"n": [1]}, geometry=[s], crs="EPSG:32618")
        grid, epsg, cuts = shp_io.build_with_stream(
            bd, sdf, elength=300.0)
        assert grid.area == 1
        assert len(cuts) == 1
        n = shp_io.apply_cuts(grid, cuts)
        assert n >= 2              # stream entered & exited the domain
        g2 = generate(grid, engine="advancing_front",
                      progress=lambda p, m: None)
        assert g2.ne > 0

    def test_write_reach(self, tmp_path):
        from gridbldr.core import river
        bd = gpd.GeoDataFrame({"n": [1]},
                              geometry=[_poly_boundary()],
                              crs="EPSG:32618")
        s = LineString([(500, 100), (4500, 4800)])
        sdf = gpd.GeoDataFrame({"n": [1]}, geometry=[s], crs="EPSG:32618")
        grid, _, cuts = shp_io.build_with_stream(bd, sdf)
        p = str(tmp_path / "stream.reach")
        shp_io.write_reach_file(grid, p, cuts, name="riv")
        name, rows = river.read_reach(p)
        assert name == "riv"
        assert len(rows) >= 1
        # each row references a real node with a positive length
        for node, length in rows:
            assert 1 <= node <= grid.nn
            assert length > 0
