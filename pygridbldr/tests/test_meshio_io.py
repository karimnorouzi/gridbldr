"""Tests for gridbldr.core.meshio_io (meshio bridge / VTK fallback)."""
import os

import pytest

from gridbldr.core.generator import generate
from gridbldr.core.grid import Grid
from gridbldr.core.meshio_io import (
    meshio_available,
    grid_to_meshio,
    meshio_to_grid,
    write_mesh,
    read_mesh,
    _meshio,
)

from conftest import build_square

needs_meshio = pytest.mark.skipif(
    not meshio_available(), reason="meshio not installed")


def _filled():
    g = build_square(elength=400.0)
    generate(g, engine="advancing_front", progress=lambda p, m: None)
    return g


class TestFallback:
    def test_write_mesh_vtk_legacy(self, tmp_path, monkeypatch):
        g = _filled()
        g.nprop = [float(i % 5) for i in range(g.nn)]
        out = str(tmp_path / "mesh.vtk")
        # force the no-meshio fallback path (the test exercises the
        # pure-Python legacy writer regardless of meshio being installed)
        monkeypatch.setattr("gridbldr.core.meshio_io._meshio",
                            lambda: None)
        write_mesh(g, out)
        assert os.path.exists(out)
        text = open(out).read()
        assert "DATASET UNSTRUCTURED_GRID" in text
        assert f"POINTS {g.nn}" in text
        assert f"CELLS {g.ne}" in text

    @needs_meshio
    def test_read_mesh_roundtrip(self, tmp_path):
        g = _filled()
        out = str(tmp_path / "mesh.vtk")
        write_mesh(g, out)
        g2 = read_mesh(out)
        assert g2.nn == g.nn
        assert g2.ne == g.ne

    @needs_meshio
    def test_grid_to_meshio_roundtrip(self):
        mi = _meshio()
        g = _filled()
        mesh = grid_to_meshio(g)
        assert len(mesh.points) == g.nn
        g2 = meshio_to_grid(mesh)
        assert g2.nn == g.nn and g2.ne == g.ne
        # coordinates preserved
        for i in range(g.nn):
            assert g2.x[i] == pytest.approx(g.x[i])
            assert g2.y[i] == pytest.approx(g.y[i])
