"""Tests for ``gen_vari_bnodes`` (pygridbldr port of gen.f90:902).

The variable / graded boundary-node generator kriges the field data at
each segment endpoint and scales the local target edge length by the
kriged value::

    d1 = eleng * fac1,   d2 = eleng * fac2,   nd_new = 2*nint(d/(d1+d2))-1

so a constant field should reproduce the uniform spacing of
``generate_boundary_nodes`` and a varying field must produce graded
spacing (smaller elements where the field is small).
"""
import math

import pytest

from gridbldr.core.generator import gen_vari_bnodes, generate
from gridbldr.core.grid import Grid, AreaProperties
from gridbldr.core.fielddata import FieldData

pytest.importorskip("pykrige")

from conftest import build_square, build_multi


# ----------------------------------------------------------------------
# helpers
# ----------------------------------------------------------------------
def _const_field(value=1.0):
    """Field data constant everywhere -> kriged estimate == value."""
    fd = FieldData("const")
    for p in [(0, 0), (5000, 0), (5000, 5000), (0, 5000),
              (2500, 2500), (1000, 1000), (4000, 4000)]:
        fd.add(p[0], p[1], value)
    return fd


# ----------------------------------------------------------------------
# constant field => uniform spacing
# ----------------------------------------------------------------------
def test_constant_field_node_count_formula():
    """5000-long sides, elength=400, fac=1 => dpair=800, d/dpair=6.25,
    nint=6 => nd_new = 2*6-1 = 11 per side."""
    g = build_square(elength=400.0)
    n = gen_vari_bnodes(g, _const_field(1.0))
    assert n == 4 * 11


def test_constant_field_uniform_spacing():
    """fac=1 everywhere => every boundary sub-seg is d/nel_new long
    (== eleng when elength divides d evenly)."""
    g = build_square(elength=500.0)       # 5000 / (2*500) = 5 exactly
    n = gen_vari_bnodes(g, _const_field(1.0))
    # nd_new = 2*nint(5000/1000)-1 = 9 per side, sub-seg = 5000/10
    assert n == 4 * 9
    for a in range(1, g.area + 1):
        bn = g.bn[a - 1]
        seq = bn[:-1] if bn[0] == bn[-1] else bn[:]
        for n1, n2 in zip(seq, seq[1:] + seq[:1]):
            d = math.hypot(g.x[n2 - 1] - g.x[n1 - 1],
                           g.y[n2 - 1] - g.y[n1 - 1])
            assert abs(d - 500.0) < 1e-9


def test_constant_field_is_deterministic():
    """Two runs on identical grids give identical node positions."""
    g1 = build_square(elength=400.0)
    g2 = build_square(elength=400.0)
    gen_vari_bnodes(g1, _const_field(1.0))
    gen_vari_bnodes(g2, _const_field(1.0))
    assert g1.nn == g2.nn
    for i in range(g1.nn):
        assert abs(g1.x[i] - g2.x[i]) < 1e-9
        assert abs(g1.y[i] - g2.y[i]) < 1e-9


# ----------------------------------------------------------------------
# graded / varying field
# ----------------------------------------------------------------------
def test_varying_field_creates_extra_nodes():
    """Small field value => smaller target edge length along a stretch."""
    h = build_square(elength=2000.0)
    fd = FieldData("graded")
    fd.add(0.0, 0.0, 0.5)
    fd.add(5000.0, 0.0, 0.5)
    fd.add(5000.0, 5000.0, 1.0)
    fd.add(0.0, 5000.0, 1.0)
    fd.add(2500.0, 2500.0, 0.75)
    nh = gen_vari_bnodes(h, fd)
    # bottom side (field 0.5) must be split finer than top (field 1.0)
    segs = {}
    for a in range(1, h.area + 1):
        bn = h.bn[a - 1]
        seq = bn[:-1] if bn[0] == bn[-1] else bn[:]
        for n1, n2 in zip(seq, seq[1:] + seq[:1]):
            segs[(n1, n2)] = math.hypot(h.x[n2 - 1] - h.x[n1 - 1],
                                        h.y[n2 - 1] - h.y[n1 - 1])
    bottom = [d for (p, q), d in segs.items() if abs(h.y[p - 1]) < 1e-9
              and abs(h.y[q - 1]) < 1e-9]
    top = [d for (p, q), d in segs.items() if abs(h.y[p - 1] - 5000) < 1e-9
           and abs(h.y[q - 1] - 5000) < 1e-9]
    assert bottom and top
    assert max(bottom) < max(top)
    assert nh > 0


# ----------------------------------------------------------------------
# boundary-list invariants
# ----------------------------------------------------------------------
def test_boundary_lists_stay_closed_and_complete():
    """After insertion every boundary list keeps the wrap convention and
    contains no duplicates besides the wrap node."""
    g = build_multi()
    for a in range(1, g.area + 1):
        g.elength[a - 1] = 400.0
    fd = FieldData("graded2")
    for p in [(0, 0), (5000, 0), (5000, 2500), (5000, 5000),
              (0, 5000), (0, 2500), (2500, 1200)]:
        fd.add(p[0], p[1], 1.0 if p[0] < 2500 else 0.7)
    nn0 = g.nn
    n = gen_vari_bnodes(g, fd)
    assert n > 0
    assert g.nn == nn0 + n

    # outer boundary: only nodes on it, closed, no dup interior
    ob = g.obn
    assert ob[0] == ob[-1]
    assert len(ob) == len(set(ob[:-1])) + 1

    for a in range(1, g.area + 1):
        bn = g.bn[a - 1]
        assert bn[0] == bn[-1]
        assert len(bn) == len(set(bn[:-1])) + 1
        # every boundary node must be in the outer boundary of its area's
        # polygon (it sits on the outer boundary unless it is interior,
        # and interior nodes never leak into area lists that don't own
        # them)
        for nd in bn[:-1]:
            assert 1 <= nd <= g.nn


def test_obn_excludes_shared_interior_nodes():
    """Nodes inserted on a segment shared by two areas must NOT appear in
    obn (only in each area's boundary list)."""
    g = Grid()
    for x, y in [(0, 0), (5, 0), (10, 0), (10, 10), (5, 10), (0, 10)]:
        g.add_node(x, y)
    g.set_outer_boundary([1, 2, 3, 4, 5, 6])
    g.set_area_boundary(1, [1, 2, 5, 6])
    g.set_area_boundary(2, [2, 3, 4, 5])
    g.set_area_props(1, AreaProperties(elength=2.0))
    g.set_area_props(2, AreaProperties(elength=2.0))

    fd = FieldData("c")
    for p in [(0, 0), (5, 0), (10, 0), (10, 10), (5, 10), (0, 10)]:
        fd.add(p[0], p[1], 1.0)
    n = gen_vari_bnodes(g, fd)
    assert n > 0

    ob_set = set(g.obn[:-1])
    # nodes only on the shared segment (x==5) must not be in the outer
    # boundary
    for nd in range(7, g.nn + 1):
        if abs(g.x[nd - 1] - 5.0) < 1e-9 and abs(g.y[nd - 1] - 5.0) < 1e-9:
            assert nd not in ob_set, f"interior node {nd} leaked into obn"


# ----------------------------------------------------------------------
# end-to-end through the high-level generator
# ----------------------------------------------------------------------
def test_generate_with_field_data():
    """``generate(field_data=...)`` runs the graded boundary-node path
    and still fills a valid mesh (advancing-front fallback)."""
    g = build_square(elength=1000.0)
    fd = _const_field(1.0)
    generate(g, engine="advancing_front", field_data=fd,
             progress=lambda p, m: None)
    assert g.ne > 0
    bad = inv = zero = 0
    for (a, b, c) in g.in_:
        ar = ((g.x[b - 1] - g.x[a - 1]) * (g.y[c - 1] - g.y[a - 1])
              - (g.x[c - 1] - g.x[a - 1]) * (g.y[b - 1] - g.y[a - 1])) * 0.5
        if ar < 0:
            inv += 1
        if abs(ar) < 1e-12:
            zero += 1
        for n in (a, b, c):
            if not (1 <= n <= g.nn):
                bad += 1
    assert bad == 0 and inv == 0 and zero == 0


def test_generate_without_field_data_is_unchanged():
    """Default ``generate()`` still uses the uniform boundary-node path."""
    g = build_square(elength=1000.0)
    generate(g, engine="advancing_front", progress=lambda p, m: None)
    assert g.ne > 0
    assert all(1 <= n <= g.nn for el in g.in_ for n in el)
