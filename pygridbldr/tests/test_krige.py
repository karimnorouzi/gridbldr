"""Tests for gridbldr.core.krige (semivariogram fitting, kriging)."""
import math
import os

import pytest

from gridbldr.core.grid import Grid
from gridbldr.core.generator import generate
from gridbldr.core.fielddata import FieldData
from gridbldr.core import krige as krg
from gridbldr.core.krige import (
    empirical_semivariogram,
    fit_semivariogram,
    krige_point,
    krige_nodes,
    krige_elements,
)

from conftest import build_square


def _fd(n=20):
    """Field data lying on the plane z = 2*x - y (so kriging with a
    linear variogram should reproduce the plane exactly at any point)."""
    fd = FieldData("plane")
    dx, dy = 1.0, 1.0
    side = int(math.ceil(math.sqrt(n)))
    k = 0
    for i in range(side):
        for j in range(side):
            if k >= n:
                break
            x = i * dx
            y = j * dy
            fd.add(x, y, 2.0 * x - y)
            k += 1
    return fd


def _filled():
    g = build_square(elength=400.0)
    generate(g, engine="advancing_front", progress=lambda p, m: None)
    return g


class TestEmpiricalSemivariogram:
    def test_two_points(self):
        fd = FieldData("a")
        fd.add(0.0, 0.0, 0.0)
        fd.add(1.0, 0.0, 2.0)
        hs, gs = empirical_semivariogram(fd, nbins=1)
        assert len(hs) == 1 and len(gs) == 1
        # lag 1, semivariance = 0.5*(2)^2 = 2
        assert abs(hs[0] - 1.0) < 1e-9
        assert abs(gs[0] - 2.0) < 1e-9

    def test_less_than_two(self):
        fd = FieldData("a")
        fd.add(0.0, 0.0, 1.0)
        hs, gs = empirical_semivariogram(fd)
        assert hs == [] and gs == []


class TestFitSemivariogram:
    def test_fits_linear(self):
        fd = _fd(30)
        vg = fit_semivariogram(fd, model="linear")
        assert vg.model == "linear"
        assert vg.sigma2 > 0
        assert vg.range > 0
        # a linear model's value at small h grows with h
        assert vg(0.1) < vg(1.0)

    def test_default_model_from_fd(self):
        fd = _fd(30)
        fd.variogram.model = "spherical"
        vg = fit_semivariogram(fd)
        assert vg.model == "spherical"


class TestKrigePoint:
    def test_exact_on_data_point(self):
        fd = _fd(20)
        # kriging is an exact interpolator: it reproduces the value at
        # every field-data point.
        est, stdev, _ = krige_point(fd, 2.0, 1.0)
        assert est == pytest.approx(2.0 * 2.0 - 1.0, abs=1e-6)
        assert stdev >= 0.0

    def test_npoints_selection(self):
        fd = _fd(20)
        est_all, _, _ = krige_point(fd, 2.0, 1.0, npoints=None)
        est_few, _, _ = krige_point(fd, 2.0, 1.0, npoints=6)
        # both are exact at the data point regardless of point count
        assert est_all == pytest.approx(3.0, abs=1e-6)
        assert est_few == pytest.approx(3.0, abs=1e-6)

    def test_empty_fd(self):
        fd = FieldData("empty")
        assert krige_point(fd, 0.0, 0.0) == (0.0, 0.0, None)


class TestKrigeMesh:
    def test_krige_nodes(self):
        g = _filled()
        fd = _fd(20)
        krige_nodes(g, fd)
        assert len(g.nprop) == g.nn
        # the first node at (0,0) should be (near) the plane value 0
        assert abs(g.nprop[0] - 0.0) < 1e-6

    def test_krige_elements(self):
        g = _filled()
        fd = _fd(20)
        krige_elements(g, fd)
        assert len(g.eprop) == g.ne


class TestKrigNpoints:
    def test_writes_file(self, tmp_path):
        g = Grid()
        g.add_node(2.0, 1.0)
        fd = _fd(12)
        p = krg.test_krig_npoints(g, fd, npts_start=3, npts_end=12,
                                  path=str(tmp_path / "k.dat"))
        assert os.path.exists(p)
        text = open(p).read()
        assert 'variables="npoints","nprop","norm","stderr"' in text
        assert 'zone t= "1"' in text
        rows = text.splitlines()[2:]
        # k starts at npts_end and steps down by 5 *below* npts_start
        # (Fortran: do k=npts_end,npts_start,-5)
        ks = [int(r.split()[0]) for r in rows if r.strip()]
        assert ks == [12, 7]
        # the node (2,1) is a data point, so the estimate is exact
        first = rows[0].split()
        assert float(first[1]) == pytest.approx(2.0 * 2.0 - 1.0, abs=1e-6)
        # norm (difference from the npts_end value) is 0 on row 1
        assert abs(float(first[2])) < 1e-9

    def test_too_few_points_raises(self, tmp_path):
        g = Grid()
        g.add_node(0.0, 0.0)
        fd = FieldData("tiny")
        fd.add(0.0, 0.0, 1.0)
        fd.add(1.0, 0.0, 2.0)
        with pytest.raises(ValueError):
            krg.test_krig_npoints(g, fd)


class TestKrigePointDrift:
    def test_second_order_drift(self):
        # z = x^2 + y^2; a drift-2 kriging can reproduce it exactly at
        # the field points (it is an exact interpolator)
        fd = FieldData("quad")
        for i in range(5):
            for j in range(5):
                x, y = float(i), float(j)
                fd.add(x, y, x * x + y * y)
        est, _, drift = krige_point(fd, 2.0, 2.0, drift_order=2)
        assert est == pytest.approx(8.0, abs=1e-5)
        assert drift is not None
