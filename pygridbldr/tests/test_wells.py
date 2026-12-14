"""Tests for gridbldr.core.wells."""
import os

import pytest

from gridbldr.core.grid import Grid, AreaProperties
from gridbldr.core import wells, iofmt

from conftest import build_square, build_multi, DEMO


def _filled_square(elength=400.0):
    """A square that has been meshed (well placement expects a mesh)."""
    from gridbldr.core.generator import generate
    g = build_square(elength=elength)
    generate(g, engine="advancing_front", progress=lambda p, m: None)
    return g


class TestFindNode:
    def test_finds_closest(self):
        g = Grid()
        g.add_node(0.0, 0.0)
        g.add_node(10.0, 0.0)
        g.add_node(0.0, 10.0)
        assert wells.find_node(g, 9.0, 0.5) == 2
        assert wells.find_node(g, 0.1, 9.0) == 3
        assert wells.find_node(g, 5.0, 5.0) == 1  # tie -> first

    def test_xy_ratio(self):
        g = Grid()
        g.add_node(0.0, 0.0)
        g.add_node(100.0, 0.0)
        # without ratio, (50,1) is closest to node 2's line
        assert wells.find_node(g, 90.0, 1.0, xy_ratio=10.0) == 2


class TestReadWells:
    def test_read_real_demo(self):
        """demo/mydata/sample wells.wel has 3 wells at esize 0.1."""
        g = _filled_square(elength=400.0)
        esize, ws = wells.read_wells(g, os.path.join(
            DEMO, "mydata", "sample wells.wel"))
        assert esize == 0.1
        assert len(ws) == 3
        # each has a node within the grid
        for x, y, node in ws:
            assert 1 <= node <= g.nn

    def test_rejects_file(self, tmp_path):
        g = _filled_square(elength=400.0)
        # write a wells file with two identical coords -> the 2nd is
        # rejected once the node is flagged (the flag is set by
        # make_wells, not by read_wells, mirroring well.f90)
        p = tmp_path / "test.wel"
        with open(p, "w") as f:
            f.write("0.1\n")
            cx, cy = g.x[0], g.y[0]
            f.write(f"{cx} {cy}\n")
            f.write(f"{cx} {cy}\n")
        # first read places both (node not yet flagged)
        esize, ws = wells.read_wells(g, str(p))
        assert len(ws) == 2
        wells.make_wells(g, ws, relax=False)
        # second read: the same coords now hit a flagged node -> reject
        esize, ws2 = wells.read_wells(g, str(p))
        assert len(ws2) == 0
        rp = tmp_path / "test.wel.rejects"
        assert rp.exists()
        txt = rp.read_text()
        assert "Well#" in txt


class TestMakeWells:
    def test_moves_and_flags(self):
        g = _filled_square(elength=400.0)
        wn = wells.find_node(g, 100.0, 100.0)
        before = (g.x[wn - 1], g.y[wn - 1])
        wells.make_wells(g, [(100.0, 100.0, wn)], relax=False)
        assert g.x[wn - 1] == 100.0 and g.y[wn - 1] == 100.0
        assert g.node_flag[wn - 1] & (1 << iofmt.WELL)


class TestRefineWells:
    def test_refinement_converges(self):
        """After refinement well node spacing <= well_esize."""
        g = _filled_square(elength=400.0)   # large elements
        esize, ws = wells.read_wells(g, os.path.join(
            DEMO, "mydata", "sample wells.wel"))
        wells.make_wells(g, ws, relax=True)
        rounds = wells.refine_wells(g, ws, esize,
                                    progress=lambda p, m: None)
        assert rounds >= 1
        for x, y, jw in ws:
            sp = wells.node_spacing(g, jw)
            assert sp <= esize + 1e-9 or sp == 0.0
        # every well node is still flagged
        for _, _, jw in ws:
            assert g.node_flag[jw - 1] & (1 << iofmt.WELL)
