"""Tests for gridbldr.core.overlay."""
import os

import pytest

from gridbldr.core.grid import Grid
from gridbldr.core import overlay

from conftest import DEMO


class TestReadDemo:
    def test_read_real_demo(self):
        """demo/waterloo moraine.ovr has 33 point-lists."""
        ovr = overlay.read_overlay(os.path.join(DEMO, "waterloo moraine.ovr"))
        assert ovr.nlists == 33
        assert ovr.plan_view is True
        assert ovr.xstop == -999.0 and ovr.ystop == -999.0
        # every list has at least one point
        for lst in ovr.lists:
            assert len(lst) >= 1

    def test_tagged_roundtrip(self, tmp_path):
        ovr = overlay.read_overlay(os.path.join(DEMO, "waterloo moraine.ovr"))
        p = str(tmp_path / "tagged.ovr")
        ovr.write(p, tag=True)
        ovr2 = overlay.read_overlay(p)
        assert ovr2.nlists == ovr.nlists
        for a, b in zip(ovr.lists, ovr2.lists):
            assert len(a) == len(b)
            for (x1, y1), (x2, y2) in zip(a, b):
                assert abs(x1 - x2) < 1e-9
                assert abs(y1 - y2) < 1e-9


class TestOverlayHelpers:
    def test_bounds(self):
        ovr = overlay.Overlay()
        ovr.append([(0, 0), (10, 0)])
        ovr.append([(5, -2), (1, 3)])
        # Overlay.bounds returns (xmin, xmax, ymin, ymax)
        assert ovr.bounds() == (0.0, 10.0, -2.0, 3.0)

    def test_flattened(self):
        ovr = overlay.Overlay()
        ovr.append([(1, 1), (2, 2)])
        ovr.append([(3, 3)])
        assert ovr.flattened() == [(1, 1), (2, 2), (3, 3)]


class TestReadOvrToGrid:
    def test_makes_square_boundary(self, tmp_path):
        p = str(tmp_path / "sq.ovr")
        with open(p, "w") as f:
            f.write("square\nT\n-999. -999.\n")
            f.write("0 0\n100 0\n100 100\n0 100\n-999. -999.\n")
        g = overlay.read_ovr_to_grid(p)
        assert g.nn == 4
        assert g.area == 1
        assert g.obn[0] == g.obn[-1]
        assert g.bn[0][0] == g.bn[0][-1]
        assert abs(g.x[1] - 100.0) < 1e-9
