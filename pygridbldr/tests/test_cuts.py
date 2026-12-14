"""Tests for gridbldr.core.cuts (area-boundary splitting / .gen cuts)."""
import os

from gridbldr.core.grid import Grid, AreaProperties
from gridbldr.core.geometry import polygon_area
from gridbldr.core import cuts, iofmt

from conftest import DEMO

GEN_WITH_CUT = """simple cut test
           6           2
 T
   0.000000000000000E+000   10.0000000000000       0.000000000000000E+000
   10.0000000000000     
   1.000000    
  0.0000000E+00
  0.000000000000000E+000  0.000000000000000E+000      
  10.0000000000000        0.000000000000000E+000      
  10.0000000000000        10.0000000000000       
  0.000000000000000E+000  10.0000000000000       
  2.000000000000000       5.000000000000000      
  8.000000000000000       5.000000000000000      
          4
          4           1           2           3           4
          4
  20.00000    
  2.000000    
           1
 F
          4
         4         1         2         3         4
  20.00000    
  2.000000    
           1
 F
          2
         0         5         6
"""


def _square(interior_cut=True):
    """A 10x10 square; optionally with boundary midpoints so the cut
    endpoints coincide with existing nodes."""
    g = Grid()
    g.add_node(0, 0)      # 1
    g.add_node(10, 0)     # 2
    g.add_node(10, 10)    # 3
    g.add_node(0, 10)     # 4
    if not interior_cut:
        g.add_node(10, 5)    # 5 right-edge midpoint
        g.add_node(0, 5)     # 6 left-edge midpoint
        outer = [1, 2, 5, 3, 4, 6]
        g.set_outer_boundary(outer)
        g.set_area_boundary(1, outer)
        g.set_area_props(1, AreaProperties(elength=2.0))
        return g
    g.set_outer_boundary([1, 2, 3, 4])
    g.set_area_boundary(1, [1, 2, 3, 4])
    g.set_area_props(1, AreaProperties(elength=2.0))
    return g


def _poly_area(grid, area):
    bn = grid.bn[area - 1]
    return polygon_area([grid.x[n - 1] for n in bn],
                        [grid.y[n - 1] for n in bn])


class TestGenCutsFromFile:
    def test_reads_cut_line(self, tmp_path):
        p = tmp_path / "test.gen"
        p.write_text(GEN_WITH_CUT)
        assert cuts.gen_cuts_from_file(str(p)) == [[5, 6]]

    def test_no_cuts_in_demo_files(self):
        assert cuts.gen_cuts_from_file(os.path.join(DEMO, "bnds.gen")) == []
        assert cuts.gen_cuts_from_file(os.path.join(DEMO, "aa.gen")) == []

    def test_plan_section_two_elengths(self, tmp_path):
        # plan_view=F writes two elength values per area (elength,
        # y_elength); the parser must read both before the stretch etc.
        gen = """plan section cut test
           6           2
 F
   0.000000000000000E+000   10.0000000000000       0.000000000000000E+000
   10.0000000000000     
   1.000000    
  0.0000000E+00
  0.000000000000000E+000  0.000000000000000E+000      
  10.0000000000000        0.000000000000000E+000      
  10.0000000000000        10.0000000000000       
  0.000000000000000E+000  10.0000000000000       
  2.000000000000000       5.000000000000000      
  8.000000000000000       5.000000000000000      
          4
          4           1           2           3           4
          4
  20.00000    
  20.00000    
  2.000000    
           1
 F
          4
         4         1         2         3         4
  20.00000    
  20.00000    
  2.000000    
           1
 F
          2
         0         5         6
"""
        p = tmp_path / "test.gen"
        p.write_text(gen)
        assert cuts.gen_cuts_from_file(str(p)) == [[5, 6]]


class TestAddCut:
    def test_splits_square_in_two(self):
        g = _square()
        n = cuts.add_cut(g, [0.0, 10.0], [5.0, 5.0])
        assert n == 2
        assert g.area == 2
        assert all(abs(_poly_area(g, a) - 50.0) < 1e-9
                   for a in (1, 2))

    def test_ties_in_to_existing_nodes(self):
        g = _square(interior_cut=False)
        n0 = g.nn
        n = cuts.add_cut(g, [0.0, 10.0], [5.0, 5.0])
        assert n == 2
        # both cut ends are existing nodes -> no new nodes created
        assert g.nn == n0
        assert g.area == 2

    def test_interior_cut_extends_and_splits(self):
        g = _square()
        n0 = g.nn
        n = cuts.add_cut(g, [2.0, 8.0], [5.0, 5.0])
        assert n == 2
        # 2 boundaries crossed + 2 interior vertices = 4 new nodes
        assert g.nn == n0 + 4
        assert g.area == 2
        assert all(abs(_poly_area(g, a) - 50.0) < 1e-9
                   for a in (1, 2))

    def test_bent_cut(self):
        g = _square()
        n = cuts.add_cut(g, [0.0, 5.0, 5.0], [5.0, 5.0, 10.0])
        assert n == 2
        assert g.area == 2
        assert abs(_poly_area(g, 1) - 75.0) < 1e-9
        assert abs(_poly_area(g, 2) - 25.0) < 1e-9

    def test_split_hole_is_quartered(self):
        # outer square + inner square hole; the cut halves each hole
        g = Grid()
        g.add_node(0, 0); g.add_node(10, 0); g.add_node(10, 10)
        g.add_node(0, 10)
        g.add_node(3, 3); g.add_node(7, 3); g.add_node(7, 7)
        g.add_node(3, 7)
        g.set_outer_boundary([1, 2, 3, 4])
        g.set_area_boundary(1, [1, 2, 3, 4])
        g.set_area_boundary(2, [5, 6, 7, 8])
        g.hole[1] = True
        n = cuts.add_cut(g, [0.0, 10.0], [5.0, 5.0])
        assert n == 4
        # hole 1 was split into two 8-unit holes
        assert g.area == 3
        assert all(abs(_poly_area(g, a) - 8.0) < 1e-9
                   for a in (2, 3))

    def test_cut_outside_domain_no_op(self):
        g = _square()
        n = cuts.add_cut(g, [20.0, 30.0], [50.0, 50.0])
        assert n == 0
        assert g.area == 1

    def test_segments_bookkeeping_valid(self):
        g = _square()
        cuts.add_cut(g, [0.0, 10.0], [5.0, 5.0])
        # calc_segments must not raise and must cover all area edges
        segs = g.calc_segments()
        assert len(segs) > 0
        for a in (1, 2):
            bn = g.bn[a - 1]
            assert bn[0] == bn[-1]       # closed
            for i in range(len(bn) - 1):
                if bn[i] == 0 or bn[i + 1] == 0:
                    continue
                key = {bn[i], bn[i + 1]}
                assert any(key == {s[0], s[1]} for s in segs), key


class TestProcessGenFile:
    def test_process_gen_file_applies_cuts(self, tmp_path):
        p = tmp_path / "test.gen"
        p.write_text(GEN_WITH_CUT)
        g = iofmt.read_gendat(str(p))
        n = cuts.process_gen_file(g, str(p))
        assert n == 2
        # the bogus cut area was removed / replaced by the split
        assert g.area == 2
        assert all(abs(_poly_area(g, a) - 50.0) < 1e-9
                   for a in (1, 2))

    def test_build_with_cuts(self, tmp_path):
        p = tmp_path / "test.gen"
        p.write_text(GEN_WITH_CUT)
        g = cuts.build_with_cuts(str(p))
        assert g.area == 2
        assert g.nn == 10
        assert all(abs(_poly_area(g, a) - 50.0) < 1e-9
                   for a in (1, 2))

    def test_close_roundtrip_of_demo(self, tmp_path):
        # demo files have no cut lines; process_gen_file is a no-op
        for name in ("bnds.gen", "aa.gen"):
            p = os.path.join(DEMO, name)
            g = iofmt.read_gendat(p)
            a0, nn0 = g.area, g.nn
            n = cuts.process_gen_file(g, p)
            assert n == 0
            assert g.area == a0
            assert g.nn == nn0
