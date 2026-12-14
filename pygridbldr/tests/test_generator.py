"""End-to-end mesh generation tests (gridbldr.core.generator).

These cover the three regression bugs fixed along the way:

1. gmsh failed on nested holes ("Wrong mesh element size lc = 0") until
   point sizes were set on the hole-area boundary points too.
2. triangle produced a nearly-empty mesh when the region marker for a
   fill area landed inside a hole (`_region_point`).
3. the advancing-front engine rejected valid interior nodes on multi-area
   grids because `in_ob()` tested area 1 instead of the outer boundary.
"""
import os

import pytest

from gridbldr.core.generator import (
    generate,
    generate_boundary_nodes,
    _interior_point,
    _region_point,
    _node_set,
    triangulate,
)
from gridbldr.core.grid import Grid, GridGenerationError
from gridbldr.core.geometry import point_in_polygon

from conftest import build_square, build_hole, build_multi, DEMO

AVAILABLE = ["advancing_front"]          # always available
try:
    import gmsh                          # noqa: F401
    AVAILABLE.append("gmsh")
except Exception:
    pass
if os.system("which triangle >/dev/null 2>&1") == 0:
    AVAILABLE.append("triangle")


def _check_elements(grid):
    """Return (badref, inverted, zero_area) counts for a mesh."""
    nn = grid.nn
    bad = inv = zero = 0
    for (a, b, c) in grid.in_:
        for n in (a, b, c):
            if not (1 <= n <= nn):
                bad += 1
        ar = ((grid.x[b - 1] - grid.x[a - 1]) *
              (grid.y[c - 1] - grid.y[a - 1])
              - (grid.x[c - 1] - grid.x[a - 1]) *
              (grid.y[b - 1] - grid.y[a - 1])) * 0.5
        if ar < 0:
            inv += 1
        if abs(ar) < 1e-12:
            zero += 1
    return bad, inv, zero


def _centroid(grid, el):
    a, b, c = el
    return ((grid.x[a - 1] + grid.x[b - 1] + grid.x[c - 1]) / 3,
            (grid.y[a - 1] + grid.y[b - 1] + grid.y[c - 1]) / 3)


@pytest.mark.parametrize("engine", AVAILABLE)
def test_square(engine):
    g = build_square(elength=400.0)
    generate(g, engine=engine, progress=lambda p, m: None)
    assert g.ne > 100, f"{engine}: too few elements"
    bad, inv, zero = _check_elements(g)
    assert bad == 0 and inv == 0 and zero == 0


@pytest.mark.parametrize("engine", AVAILABLE)
def test_demo_bnds(engine):
    g = Grid()
    from gridbldr.core.iofmt import read_dig
    read_dig(os.path.join(DEMO, "bnds.dig"), g)
    generate(g, engine=engine, progress=lambda p, m: None)
    assert g.ne > 1000
    bad, inv, zero = _check_elements(g)
    assert bad == 0 and inv == 0 and zero == 0


@pytest.mark.parametrize("engine", AVAILABLE)
def test_multi_area(engine):
    g = build_multi()
    generate(g, engine=engine, progress=lambda p, m: None)
    bad, inv, zero = _check_elements(g)
    assert bad == 0 and inv == 0 and zero == 0
    # both areas must have elements and the assignment must be right
    assert set(g.el_area) == {1, 2}
    polys = {}
    for a in (1, 2):
        bn = g.bn[a - 1]
        seq = bn[:-1]
        polys[a] = ([g.x[n - 1] for n in seq], [g.y[n - 1] for n in seq])
    for k, el in enumerate(g.in_):
        cx, cy = _centroid(g, el)
        assert point_in_polygon(cx, cy, *polys[g.el_area[k]]), \
            f"element {k} centroid not in its area"


HOLE_ENGINES = [e for e in AVAILABLE if e in ("gmsh", "triangle")]\
    or ["advancing_front"]


@pytest.mark.parametrize("engine", HOLE_ENGINES)
def test_hole_area(engine):
    """gmsh and triangle must produce a mesh with no elements inside
    the hole (the advancing-front scheme fills single loops only)."""
    g = build_hole()
    generate(g, engine=engine, progress=lambda p, m: None)
    bad, inv, zero = _check_elements(g)
    assert bad == 0 and inv == 0 and zero == 0
    in_hole = 0
    for el in g.in_:
        cx, cy = _centroid(g, el)
        if 1000 < cx < 4000 and 1000 < cy < 4000:
            in_hole += 1
    assert in_hole == 0, f"{engine}: {in_hole} elements inside hole"


@pytest.mark.skipif("triangle" not in AVAILABLE,
                    reason="triangle engine not available")
def test_triangle_min_elements():
    """Regression: the triangle engine once computed only ~84 elements
    (filling the hole) because the region marker landed inside it."""
    g = build_hole()
    generate(g, engine="triangle", progress=lambda p, m: None)
    assert g.ne > 300, "triangle under-filled the annulus"


class TestRegionPoint:
    def test_avoids_hole(self, hole):
        x, y = _region_point(hole, 1, [2])
        assert not (1000 < x < 4000 and 1000 < y < 4000)
        assert hole.in_ob(x, y)

    def test_single_area(self, square):
        x, y = _region_point(square, 1, [])
        assert square.in_ob(x, y)
        assert square.in_area(1, x, y)

    def test_no_shapely_fallback(self, square, monkeypatch):
        # even if shapely is missing, a usable point is returned
        import builtins
        real_import = builtins.__import__
        def deny(name, *a, **k):
            if name == "shapely":
                raise ImportError("blocked")
            return real_import(name, *a, **k)
        monkeypatch.setattr(builtins, "__import__", deny)
        x, y = _region_point(square, 1, [])
        assert square.in_ob(x, y)


class TestInteriorPoint:
    def test_in_square(self, square):
        x, y = _interior_point(square, 1)
        assert square.in_ob(x, y)


class TestNodeSet:
    def test_closed_list(self, square):
        ns = _node_set(square, 1)
        assert ns == {1, 2, 3, 4}


class TestBoundaryNodes:
    def test_inserts_on_long_edges(self):
        g = Grid()
        outer = [g.add_node(*p) for p in [(0, 0), (10000, 0),
                                          (10000, 10000), (0, 10000)]]
        g.set_outer_boundary(outer)
        g.set_area_boundary(1, outer)
        from gridbldr.core.grid import AreaProperties
        g.set_area_props(1, AreaProperties(elength=2000.0))
        generate_boundary_nodes(g, lambda p, m: None)
        # the 10000-long edges must be split into ~2000 pieces
        assert g.nn > 12, "boundary nodes not inserted"


def test_generate_errors():
    g = Grid()     # no areas
    with pytest.raises(GridGenerationError):
        generate(g, engine="advancing_front")

    g2 = Grid()
    for p in [(0, 0), (100, 0)]:
        g2.add_node(*p)
    g2.set_outer_boundary([1, 2])
    g2.set_area_boundary(1, [1, 2])        # 2 nodes: can't form a triangle
    with pytest.raises(GridGenerationError):
        generate(g2, engine="advancing_front")

    # a degenerate 3-node boundary closes as a single triangle -> ok
    g3 = Grid()
    for p in [(0, 0), (100, 0), (0, 100)]:
        g3.add_node(*p)
    g3.set_outer_boundary([1, 2, 3])
    g3.set_area_boundary(1, [1, 2, 3])
    generate(g3, engine="advancing_front", progress=lambda p, m: None)
    assert g3.ne >= 1
