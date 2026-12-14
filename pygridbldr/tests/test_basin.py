"""Tests for gridbldr.core.basin (delineation, exit elevations)."""
import math

import pytest

from gridbldr.core.generator import generate
from gridbldr.core.basin import (
    find_sub_basins,
    nodes_to_basins,
    search_basin_exit_elev,
    delineate_basins,
    basin_summary,
    nprop_from_basin_exit_elev,
)

from conftest import build_square


def _filled():
    g = build_square(elength=400.0)
    generate(g, engine="advancing_front", progress=lambda p, m: None)
    return g


def _bowl(g, cx=None, cy=None):
    """Set nprop to a cone centred at (cx, cy); default grid centre."""
    if cx is None:
        cx = (g.xmin + g.xmax) / 2.0
    if cy is None:
        cy = (g.ymin + g.ymax) / 2.0
    g.nprop = [math.hypot(g.x[i] - cx, g.y[i] - cy) for i in range(g.nn)]
    return g


class TestFindSubBasins:
    def test_single_bowl(self):
        g = _bowl(_filled())
        seeds = find_sub_basins(g)
        assert len(seeds) >= 1
        # the deepest node (lowest nprop) must be one of the seeds
        imin = min(range(g.nn), key=lambda i: g.nprop[i])
        assert (imin + 1) in seeds

    def test_two_bowls_two_seeds(self):
        g = _filled()
        g.nprop = [0.0] * g.nn
        # two separate low zones
        for i in range(g.nn):
            d1 = math.hypot(g.x[i] - 1250, g.y[i] - 1250)
            d2 = math.hypot(g.x[i] - 3750, g.y[i] - 3750)
            g.nprop[i] = min(d1, d2)
        seeds = find_sub_basins(g)
        assert len(seeds) >= 2


class TestNodesToBasins:
    def test_all_assigned(self):
        g = _bowl(_filled())
        seeds = find_sub_basins(g)
        bn = nodes_to_basins(g, seeds)
        assert len(bn) == g.nn
        assert all(b >= 1 for b in bn)
        assert max(bn) == len(seeds)

    def test_chosen_outlet(self):
        g = _bowl(_filled())
        seeds = find_sub_basins(g)
        # pick the lowest node as a chosen outlet -> basin 0
        imin = min(range(g.nn), key=lambda i: g.nprop[i])
        chosen = [imin + 1]
        bn = nodes_to_basins(g, seeds, chosen)
        assert bn[imin] == 0


class TestDelineate:
    def test_bowl_single_basin(self):
        g = _bowl(_filled())
        seeds, bn, exits = delineate_basins(g)
        assert len(exits) >= 1
        assert all(b >= 1 for b in bn)

    def test_summary(self):
        g = _bowl(_filled())
        _, bn, _ = delineate_basins(g)
        stats = basin_summary(g, bn)
        assert len(stats) >= 1
        for b, s in stats.items():
            assert s["nn"] > 0
            assert s["min"] <= s["mean"] <= s["max"]


class TestExitElevation:
    def test_single_bowl_no_outlet(self):
        # no chosen outlet -> the single basin has no drain (inf exit)
        g = _bowl(_filled())
        seeds = find_sub_basins(g)
        bn = nodes_to_basins(g, seeds)
        exits = search_basin_exit_elev(g, bn, seeds)
        # exactly one basin; with no chosen outlet exit remains inf
        assert len(exits) == 1
        assert exits[1][0] == float("inf")

    def test_chosen_outlet_sets_exit(self):
        # two bowls; choosing one seed as the outlet sets that basin's
        # exit elevation to the outlet node's nprop
        g = _filled()
        g.nprop = [min(math.hypot(g.x[i] - 1250, g.y[i] - 1250),
                       math.hypot(g.x[i] - 3750, g.y[i] - 3750))
                   for i in range(g.nn)]
        seeds = find_sub_basins(g)
        assert len(seeds) >= 2
        chosen = [seeds[0]]
        bn = nodes_to_basins(g, seeds, chosen)
        exits = search_basin_exit_elev(g, bn, seeds, chosen)
        # the chosen outlet basin's exit equals the outlet seed nprop
        # (all others drain somewhere or remain inf)
        assert len(exits) >= 1
        got = [e for b, (e, _, _) in exits.items()
               if e != float("inf")]
        assert got, "expected at least one finite exit elevation"
        assert exits[1][0] == pytest.approx(g.nprop[seeds[0] - 1], abs=1e-9)


class TestNpropFromExit:
    def test_raises_to_exit(self):
        g = _bowl(_filled())
        seeds = find_sub_basins(g)
        bn = nodes_to_basins(g, seeds)
        # force all nodes below the exit
        before = list(g.nprop)
        floors = {1: max(before) + 100.0}
        nprop_from_basin_exit_elev(g, bn, floors)
        # every node in basin 1 now at least the floor
        for i, b in enumerate(bn):
            if b == 1:
                assert g.nprop[i] >= floors[1]
        # nodes outside basin untouched
        for i, b in enumerate(bn):
            if b != 1:
                assert g.nprop[i] == before[i]
