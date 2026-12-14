"""Shared fixtures for pygridbldr tests."""
import os
import sys

import pytest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

from gridbldr.core.grid import Grid, AreaProperties  # noqa: E402

DEMO = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))),
                    "demo")


def build_square(elength=400.0):
    """A single-area square (the simplest fillable grid)."""
    g = Grid()
    outer = [g.add_node(*p) for p in [(0, 0), (5000, 0), (5000, 5000),
                                      (0, 5000)]]
    g.set_outer_boundary(outer)
    g.set_area_boundary(1, outer)
    g.set_area_props(1, AreaProperties(elength=elength))
    return g


def build_hole(fill_el=400.0, hole_el=500.0):
    """A square outer boundary with a square hole (annulus)."""
    g = Grid()
    outer = [g.add_node(*p) for p in [(0, 0), (5000, 0), (5000, 5000),
                                      (0, 5000)]]
    g.set_outer_boundary(outer)
    g.set_area_boundary(1, outer)
    g.set_area_props(1, AreaProperties(elength=fill_el))
    inner = [g.add_node(*p) for p in [(1000, 1000), (1000, 4000),
                                      (4000, 4000), (4000, 1000)]]
    g.set_area_boundary(2, inner)
    g.hole[1] = True
    g.set_area_props(2, AreaProperties(elength=hole_el, hole=True))
    return g


def build_multi():
    """Two fill areas sharing an internal boundary (split area)."""
    g = Grid()
    for x, y in [(0, 0), (5000, 0), (5000, 2500), (5000, 5000),
                 (0, 5000), (0, 2500)]:
        g.add_node(x, y)
    g.set_outer_boundary([1, 2, 4, 5])
    g.set_area_boundary(1, [1, 2, 3, 6])
    g.set_area_boundary(2, [6, 3, 4, 5])
    g.set_area_props(1, AreaProperties(elength=400.0))
    g.set_area_props(2, AreaProperties(elength=300.0))
    return g


@pytest.fixture
def square():
    return build_square()


@pytest.fixture
def hole():
    return build_hole()


@pytest.fixture
def multi():
    return build_multi()
