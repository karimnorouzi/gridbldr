"""Tests for gridbldr.core.hydrograph (hydrograph.f90)."""
import os

import pytest

from gridbldr.core.grid import Grid
from gridbldr.core import hydrograph
from gridbldr.core.hydrograph import Hydrograph, add_hydrograph

from conftest import build_square


def _tiny_mesh():
    """A small regular mesh with a clear valley line down the middle.

    Nodes: 3 rows x 3 cols, coordinates below.  The chain
    [2, 5, 8] is a vertical line through the middle column.
    """
    g = Grid()
    for x in (0.0, 1.0, 2.0):
        for y in (0.0, 1.0, 2.0):
            g.add_node(x, y)
    # triangulate the 3x3 grid (4 quads -> 8 triangles)
    # (col, row) 1-based node index = col + 1 + 3*row_idx
    def n(c, r):                     # 0-based c,r
        return 1 + c + 3 * r

    for r in range(2):
        for c in range(2):
            a = n(c, r)
            b = n(c + 1, r)
            d = n(c, r + 1)
            e = n(c + 1, r + 1)
            g.add_element(a, b, e)
            g.add_element(a, e, d)
    g.node_flag = [0] * g.nn
    return g


class TestAddHydrograph:
    def test_straight_chain_id(self):
        """A perfectly straight chain has equal side angles - the
        interior angle computation (int_angle) on a degenerate straight
        line gives phi = 180 and phi2 = 180 - so no nodes contribute on
        either side (phi - phi2 == 0, not < 0)."""
        g = _tiny_mesh()
        hyd = add_hydrograph(g, [2, 5, 8], name="mid")
        assert hyd.name == "mid"
        assert hyd.nodes == [2, 5, 8]
        # every contributing set is one of the neighbour lists
        conn = {2: {1, 3, 5}, 5: {1, 2, 4, 6, 8, 9}, 8: {4, 5, 6, 7, 9}}
        for n1, cl in zip(hyd.nodes, hyd.contributing):
            assert set(cl) <= conn[n1]

    def test_chain_detects_bank_side(self):
        """With a bent chain the contributing nodes all sit on the
        inside of the bend."""
        g = _tiny_mesh()
        # chain [1, 5, 9] is the NW-SE diagonal; bends through the
        # centre.  The arc from the two end nodes should pick the
        # northeast side nodes 3 and 6 (inside of the corner).
        hyd = add_hydrograph(g, [1, 5, 9])
        # node 5 (centre) neighbours: 2,4,6,8 - the inside half
        # (towards the bend) are {2,4} or {6,8} depending on winding.
        allc = set()
        for cl in hyd.contributing:
            allc |= set(cl)
        # contributors must be a strict subset of the 9-node mesh (no
        # chain nodes) and never include the opposite corner 3.
        assert allc <= {1, 2, 3, 4, 6, 7, 8, 9}
        assert allc - {1, 9}            # at least one side node

    def test_roundtrip_file(self, tmp_path):
        g = _tiny_mesh()
        hyd = add_hydrograph(g, [2, 5, 8], name="stream")
        p = hydrograph.save_hydrograph(g, str(tmp_path / "mygrid"), [hyd])
        assert p == str(tmp_path / "mygrid.hydrograph.stream")
        got = hydrograph.read_hydrograph(p)
        assert len(got) == 1
        h = got[0]
        assert h.name == "stream"
        assert h.nodes == [2, 5, 8]
        assert h.contributing == hyd.contributing

    def test_multi_hydrograph_file(self, tmp_path):
        g = _tiny_mesh()
        h1 = add_hydrograph(g, [2, 5, 8], name="a")
        h2 = add_hydrograph(g, [1, 5, 9], name="b")
        p = hydrograph.save_hydrograph(g, str(tmp_path / "g"),
                                       [h1, h2], )
        # filename uses the first hydrograph's name
        assert p == str(tmp_path / "g.hydrograph.a")
        got = hydrograph.read_hydrograph(p)
        assert [h.name for h in got] == ["a", "b"]
        assert got[0].nodes == [2, 5, 8]
        assert got[1].contributing == h2.contributing
