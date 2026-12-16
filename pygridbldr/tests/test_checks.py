"""Tests for gridbldr.core.checks.

Covers ``propose_drop_node`` and ``fix_short_segs_batch`` (ports of
gen2.f90:1768 / gen2.f90:2131) plus the delete helpers.
"""
import math

from gridbldr.core.grid import Grid, AreaProperties
from gridbldr.core import checks, iofmt

CH = 1 << iofmt.CHOSEN


def _rect_with_short_seg():
    """5-node rectangle (0,0)-(10,0)-(10,0.5)-(10,1)-(0,1) whose left
    side is split by a short segment (10,0)-(10,0.5)."""
    g = Grid()
    g.add_node(0.0, 0.0)      # 1
    g.add_node(10.0, 0.0)     # 2
    g.add_node(10.0, 0.5)     # 3  (short interior-to-boundary node)
    g.add_node(10.0, 1.0)     # 4
    g.add_node(0.0, 1.0)      # 5
    g.set_outer_boundary([1, 2, 3, 4, 5])
    g.set_area_boundary(1, [1, 2, 3, 4, 5])
    g.set_area_props(1, AreaProperties(elength=1.0))
    for n in [1, 2, 3, 4, 5]:
        g.node_flag[n - 1] |= CH
    return g


class TestProposeDropNode:
    def test_drops_midpoint_node(self):
        g = _rect_with_short_seg()
        # drop node 3 (the midnode of the short segment), keeping node 2
        ok = checks.propose_drop_node(g, 2, 3)
        assert ok
        assert g.nn == 4
        # node 2 moved to the midpoint of 2-3 -> (10, 0.25)
        assert abs(g.x[1] - 10.0) < 1e-12
        assert abs(g.y[1] - 0.25) < 1e-12
        # node 3 is now the last node that was (0,1) node 5
        assert abs(g.x[2]) < 1e-12 and abs(g.y[2] - 1.0) < 1e-12
        # no segment is shorter than the original short one
        for n1, n2, _, _ in g.calc_segments():
            d = math.hypot(g.x[n1 - 1] - g.x[n2 - 1],
                           g.y[n1 - 1] - g.y[n2 - 1])
            assert d >= 0.75 - 1e-12
        assert g.obn[0] == g.obn[-1]
        for bn in g.bn:
            assert bn[0] == bn[-1]

    def test_refuses_3node_boundary_with_both(self):
        """A 3-node boundary containing both endpoints cannot drop one
        of them (would leave a degenerate 2-node polygon)."""
        g = Grid()
        g.add_node(0.0, 0.0)     # 1
        g.add_node(10.0, 0.0)    # 2
        g.add_node(5.0, 1.0)     # 3
        g.set_outer_boundary([1, 2, 3])
        g.set_area_boundary(1, [1, 2, 3])
        g.set_area_props(1, AreaProperties(elength=1.0))
        ok = checks.propose_drop_node(g, 1, 2)
        assert ok is False
        assert g.nn == 3
        assert g.obn[0] == g.obn[-1]

    def test_moves_last_node_into_dropped_slot(self):
        g = Grid()
        g.add_node(0.0, 0.0)     # 1
        g.add_node(10.0, 0.0)    # 2
        g.add_node(10.0, 0.5)    # 3
        g.add_node(10.0, 1.0)    # 4
        g.add_node(20.0, 0.0)    # 5 -- will become node 3's slot
        g.add_node(20.0, 1.0)    # 6
        g.set_outer_boundary([1, 2, 3, 4, 6, 5])
        g.set_area_boundary(1, [1, 2, 3, 4, 6, 5])
        g.set_area_props(1, AreaProperties(elength=1.0))
        ok = checks.propose_drop_node(g, 2, 3)
        assert ok
        assert g.nn == 5
        # old node 6 (20,1) now lives in slot 3 (nd2's slot)
        assert abs(g.x[2] - 20.0) < 1e-12 and abs(g.y[2] - 1.0) < 1e-12
        # boundary lists have been rewritten consistently
        assert 6 not in g.obn
        assert all(0 <= n <= g.nn for bn in g.bn for n in bn)
        assert g.obn[0] == g.obn[-1]


class TestFixShortSegsBatch:
    def test_drops_short_boundary_segment(self):
        g = _rect_with_short_seg()
        n = checks.fix_short_segs_batch(g, segl=0.75)
        assert n == 1
        assert g.nn == 4
        # every remaining boundary segment is >= ~0.75
        for n1, n2, _, _ in g.calc_segments():
            d = math.hypot(g.x[n1 - 1] - g.x[n2 - 1],
                           g.y[n1 - 1] - g.y[n2 - 1])
            assert d >= 0.75 - 1e-9

    def test_leaves_long_segments_alone(self):
        g = _rect_with_short_seg()
        n = checks.fix_short_segs_batch(g, segl=0.05)   # below all
        assert n == 0
        assert g.nn == 5

    def test_requires_both_chosen(self):
        g = _rect_with_short_seg()
        # unselect node 3 (the short segment's midnode)
        g.node_flag[2] &= ~CH
        n = checks.fix_short_segs_batch(g, segl=0.75)
        assert n == 0
        assert g.nn == 5

    def test_iterates_until_stable(self):
        """A very small segl must drop several nodes across passes."""
        g = Grid()
        # 8 nodes on the left edge, short spacing 0.1
        pts = [(0.0, i * 0.1) for i in range(8)] + \
              [(10.0, 0.0), (10.0, 7.0)]
        for x, y in pts:
            g.add_node(x, y)
        left = list(range(1, 9))
        g.set_outer_boundary(left + [10, 9])
        g.set_area_boundary(1, left + [10, 9])
        g.set_area_props(1, AreaProperties(elength=0.5))
        for n in list(range(1, 11)):
            g.node_flag[n - 1] |= CH
        n0 = g.nn
        dropped = checks.fix_short_segs_batch(g, segl=0.25)
        assert dropped > 0
        assert g.nn == n0 - dropped
        # all remaining boundary segments are >= ~0.25
        for n1, n2, _, _ in g.calc_segments():
            d = math.hypot(g.x[n1 - 1] - g.x[n2 - 1],
                           g.y[n1 - 1] - g.y[n2 - 1])
            assert d >= 0.25 - 1e-9
        assert g.obn[0] == g.obn[-1]
        for bn in g.bn:
            assert bn[0] == bn[-1]
