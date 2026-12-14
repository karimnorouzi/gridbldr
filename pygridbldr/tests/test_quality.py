"""Tests for gridbldr.core.quality (mesh-quality metrics)."""
import math

import pytest

from gridbldr.core.generator import generate
from gridbldr.core.grid import Grid
from gridbldr.core.quality import (
    element_areas,
    aspect_ratios,
    min_angles,
    max_angles,
    skewness,
    delaunay_quality,
    quality_stats,
)

from conftest import build_square


def _filled():
    g = build_square(elength=400.0)
    generate(g, engine="advancing_front", progress=lambda p, m: None)
    return g


class TestAreas:
    def test_all_positive_1based(self):
        g = _filled()
        areas = element_areas(g)
        assert len(areas) == g.ne
        assert all(a > 0 for a in areas)


class TestAngles:
    def test_angles_sum(self):
        g = _filled()
        mins = min_angles(g)
        maxs = max_angles(g)
        assert len(mins) == g.ne and len(maxs) == g.ne
        for mi, ma in zip(mins, maxs):
            assert 0.0 < mi <= ma < 180.0

    def test_equilateral_60(self):
        # a single equilateral triangle: all angles 60, area constant
        g = Grid()
        g.add_node(0.0, 0.0)
        g.add_node(10.0, 0.0)
        g.add_node(5.0, 5.0 * math.sqrt(3))
        g.add_element(1, 2, 3, 1)
        assert min_angles(g) == [pytest.approx(60.0, abs=1e-9)]
        assert max_angles(g) == [pytest.approx(60.0, abs=1e-9)]


class TestAspect:
    def test_single_triangle_aspect(self):
        # right isoceles triangle 10-10-sqrt(200)
        # aspect = max_edge / min_height = sqrt(200)/(2*50/sqrt(200)) = 2
        g = Grid()
        g.add_node(0.0, 0.0)
        g.add_node(10.0, 0.0)
        g.add_node(0.0, 10.0)
        g.add_element(1, 2, 3, 1)
        asp = aspect_ratios(g)
        assert len(asp) == 1
        assert asp[0] == pytest.approx(2.0, abs=1e-9)


class TestSkew:
    def test_ideal_element_low_skew(self):
        g = Grid()
        g.add_node(0.0, 0.0)
        g.add_node(10.0, 0.0)
        g.add_node(5.0, 8.0)
        g.add_element(1, 2, 3, 1)
        s = skewness(g)
        assert len(s) == 1
        # good triangle -> skew close to 1
        assert s[0] > 0.9


class TestStats:
    def test_stats_keys(self):
        g = _filled()
        st = quality_stats(g)
        for key in ("ne", "min_area", "max_area", "mean_area",
                    "min_angle", "max_angle", "min_skew", "mean_skew",
                    "aspect_ratio_95", "delaunay"):
            assert key in st
        assert st["ne"] == g.ne
        assert st["min_area"] > 0

    def test_empty_grid(self):
        g = Grid()
        assert quality_stats(g) == {"ne": 0}
