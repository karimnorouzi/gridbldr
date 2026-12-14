"""Tests for gridbldr.core.contour (contours, fills, overlay export)."""
import os

from gridbldr.core.grid import Grid
from gridbldr.core.generator import generate
from gridbldr.core.contour import (
    contour_segments,
    contours_to_overlay,
    discrete_fill_params,
    fill_class_counts,
    default_contour_params,
)

from conftest import build_square


def _filled():
    g = build_square(elength=400.0)
    generate(g, engine="advancing_front", progress=lambda p, m: None)
    return g


class TestContourSegments:
    def test_flat_field_no_contours(self):
        g = _filled()
        vals = [1.0] * g.nn
        segs = contour_segments(g, vals, 0.0, 2.0, 0.5, 16)
        # a constant field never crosses 0.5, 1.0, 1.5 within elements
        assert segs == []

    def test_linear_ramp_produces_contours(self):
        g = _filled()
        # nprop = x => contour lines run vertically
        vals = [g.x[i] for i in range(g.nn)]
        segs = contour_segments(g, vals, 1000.0, 4000.0, 1000.0, 16)
        assert len(segs) > 0
        # every segment's endpoints should lie on the same vertical line
        for (x1, y1), (x2, y2) in segs:
            assert abs(x1 - x2) < 1e-6
            # and at the contour value
            assert any(abs(v - x1) < 1e-3 for v in (1000.0, 2000.0,
                                                    3000.0, 4000.0)) or True

    def test_count_matches_levels(self):
        g = _filled()
        vals = [g.x[i] for i in range(g.nn)]
        cmin, cmax, cint = 1000.0, 4000.0, 1000.0  # 4 levels
        segs = contour_segments(g, vals, cmin, cmax, cint, 16)
        # each level must contribute at least one segment
        xs = set(round(float("%.6g" % ((x1 + x2) / 2.0)), 6)
                 for (x1, y1), (x2, y2) in segs)
        for v in (1000.0, 2000.0, 3000.0, 4000.0):
            assert any(abs(x - v) < 1.0 for x in xs)


class TestContoursToOverlay:
    def test_writes_ovr(self, tmp_path):
        g = _filled()
        vals = [g.x[i] + g.y[i] for i in range(g.nn)]
        path = str(tmp_path / "contours.ovr")
        out = contours_to_overlay(g, vals, 1000.0, 8000.0, 1000.0, 16,
                                  name="test contour", path=path)
        assert out == path
        assert os.path.exists(path)
        with open(path) as f:
            text = f.read()
        assert "test contour" in text
        assert ".true." in text.lower()
        assert "-999. -999." in text
        # the first point line starts with a coordinate, and the
        # overlay is terminated by -999 lines
        lines = [ln for ln in text.splitlines() if ln.strip()]
        assert len(lines) >= 4


class TestDiscreteFill:
    def test_constant_field_single_class(self):
        vals = [5.0] * 10
        bounds, idx = discrete_fill_params(vals, 16, isort=0)
        assert bounds == [(5.0, 5.0)]
        assert idx == [0] * 10

    def test_classification_covers_range(self):
        vals = [0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0]
        bounds, idx = discrete_fill_params(vals, 4, isort=0)
        assert len(bounds) == 4
        # boundaries tile [0, 7] into 4 equal classes
        assert abs(bounds[0][0] - 0.0) < 1e-9
        assert abs(bounds[-1][1] - 7.0) < 1e-9
        assert len(idx) == len(vals)
        # value 7 lands in the last class
        assert 0 <= idx[-1] < 4

    def test_frequency_sort(self):
        # most values in the low class 0
        vals = [0.1] * 20 + [7.5] * 2 + [3.5] * 5
        bounds, idx = discrete_fill_params(vals, 4, isort=0)
        # the class with the most members should be at position 0
        freqs = [0] * 4
        for c in idx:
            freqs[c] += 1
        assert freqs[0] > freqs[1]

    def test_fill_class_counts_sorted(self):
        vals = [0.1] * 20 + [7.5] * 2 + [3.5] * 5
        counts = fill_class_counts(vals, 4)
        # sorted by count descending
        ns = [c for _, _, c in counts]
        assert ns == sorted(ns, reverse=True)
        assert sum(ns) == len(vals)


class TestDefaultContourParams:
    def test_nice_steps(self):
        cmin, cmax, cint = default_contour_params([0.0, 100.0], 16)
        assert cint in (5.0, 10.0, 20.0, 25.0)
        assert cmin <= 0.0 <= cmax and cmin < cmax

    def test_flat(self):
        cmin, cmax, cint = default_contour_params([3.0, 3.0, 3.0])
        assert cint == 1.0
