"""Tests for geometry helpers (gridbldr.core.geometry)."""
import pytest

from gridbldr.core.geometry import (
    int_angle,
    point_in_polygon,
    polygon_area,
    segment_length,
    segments_intersect,
)


class TestIntAngle:
    def test_fortran_faithful(self):
        # faithful port of gen2.f90 int_angle.  For the CCW corner
        # (1,0)->(0,0)->(0,1), fxy>0 so the *exterior* angle 270 is
        # returned (matching the Fortran).
        a = int_angle(1, 0, 0, 0, 0, 1)
        assert 269.0 < a < 271.0

    def test_cw_corner(self):
        # (0,1)->(0,0)->(1,0): fxy<0 so the small angle 90 is returned
        a = int_angle(0, 1, 0, 0, 1, 0)
        assert 89.0 < a < 91.0

    def test_straight(self):
        a = int_angle(0, 1, 0, 0, 0, -1)
        assert 179.0 < a < 181.0


class TestPointInPolygon:
    def test_square(self):
        px = [0, 4, 4, 0, 0]
        py = [0, 0, 4, 4, 0]
        assert point_in_polygon(2, 2, px, py) is True
        assert point_in_polygon(5, 2, px, py) is False
        assert point_in_polygon(2, 5, px, py) is False

    def test_notched_polygon(self):
        # a non-convex polygon with a notch
        px = [0, 10, 10, 6, 6, 10, 10, 0, 0, 0]
        py = [0, 0, 4, 4, 6, 6, 10, 10, 8, 0]
        assert point_in_polygon(8, 5, px, py) is False   # in notch
        assert point_in_polygon(2, 2, px, py) is True
        assert point_in_polygon(8, 2, px, py) is True


class TestPolygonArea:
    def test_ccw_positive(self):
        px = [0, 1, 1, 0, 0]
        py = [0, 0, 1, 1, 0]
        assert polygon_area(px, py) == pytest.approx(1.0)

    def test_cw_negative(self):
        px = [0, 0, 1, 1, 0]
        py = [0, 1, 1, 0, 0]
        assert polygon_area(px, py) == pytest.approx(-1.0)


class TestSegmentLength:
    def test_3_4_5(self):
        assert segment_length(0, 0, 3, 4) == pytest.approx(5.0)

    def test_zero(self):
        assert segment_length(1, 1, 1, 1) == 0.0


class TestSegmentsIntersect:
    def test_cross(self):
        assert segments_intersect(0, 0, 2, 2, 0, 2, 2, 0) is True

    def test_parallel(self):
        assert segments_intersect(0, 0, 2, 0, 0, 1, 2, 1) is False

    def test_chain_touch(self):
        # segments that share an endpoint do "intersect" (endpoint)
        assert segments_intersect(0, 0, 1, 1, 1, 1, 2, 0) is True
