"""Mesh I/O through the ``meshio`` package (optional dependency).

``meshio`` adds support for dozens of mesh formats (``.msh`` Gmsh,
``.vtk`` / ``.vtu``, ``.xdmf``, ``.exo``…).  These helpers convert
between a :class:`gridbldr.core.grid.Grid` and a ``meshio.Mesh`` and
read/write meshes directly, with a graceful pure-Python fallback when
``meshio`` is not installed.

The meshio path is only used when the caller explicitly asks for it
(``engine="meshio"`` type conversions); the rest of pygridbldr never
imports meshio, so the package stays lightweight.
"""
from __future__ import annotations

import os
from typing import List, Optional, Sequence

from .grid import Grid


def _meshio():
    try:
        import meshio
        return meshio
    except ImportError:
        return None


def meshio_available() -> bool:
    return _meshio() is not None


def grid_to_meshio(grid: Grid) -> object:
    """Convert a :class:`Grid` to a ``meshio.Mesh``.

    Node coordinates become 2-D points (z = ``nprop`` if set).
    ``cell_data["area"]`` holds the element→area numbers.
    """
    mi = _meshio()
    if mi is None:
        raise ImportError("meshio is required for grid_to_meshio")
    try:
        import numpy as _np
    except ImportError:
        _np = None

    def _arr(a):
        if _np is not None and not isinstance(a, _np.ndarray):
            return _np.asarray(a)
        return a

    pts = [[grid.x[i], grid.y[i], grid.nprop_at(i + 1)]
           for i in range(grid.nn)]
    cells = [("triangle", [[e[0] - 1, e[1] - 1, e[2] - 1]
                           for e in grid.in_])]
    cdata = {"area": [_arr(grid.el_area)]}
    pdata = {}
    if grid.nprop:
        pdata["nprop"] = _arr(grid.nprop)
    if grid.eprop:
        cdata["eprop"] = [_arr(grid.eprop)]
    return mi.Mesh(_arr(pts), cells, point_data=pdata, cell_data=cdata)


def meshio_to_grid(mesh, grid: Optional[Grid] = None) -> Grid:
    """Convert a ``meshio.Mesh`` to a :class:`Grid`.

    Only triangle cells are imported (quad cells are split into two
    triangles).  If the mesh has a ``point_data`` array named ``nprop``
    (or ``z``) it is stored as the node property; ``cell_data["area"]``
    is stored as the element→area number.
    """
    grid = grid or Grid()
    pts = mesh.points
    if pts.shape[1] >= 2:
        for row in pts:
            grid.add_node(float(row[0]), float(row[1]))
    # nodes
    n0 = grid.nn
    area_default = 1
    for block in mesh.cells:
        try:
            cid, cells = block.type, block.data
        except AttributeError:
            cid, cells = block
        if cid == "triangle":
            for t in cells:
                grid.add_element(int(t[0]) + 1, int(t[1]) + 1,
                                 int(t[2]) + 1)
        elif cid == "quad":
            for q in cells:
                i0, i1, i2, i3 = (int(v) + 1 for v in q)
                grid.add_element(i0, i1, i2)
                grid.add_element(i0, i2, i3)
    # properties
    if grid.nn and "nprop" in getattr(mesh, "point_data", {}):
        grid.nprop = [float(v) for v in mesh.point_data["nprop"]]
    elif grid.nn and "z" in getattr(mesh, "point_data", {}):
        grid.nprop = [float(v) for v in mesh.point_data["z"]]
    if "area" in getattr(mesh, "cell_data", {}):
        flat = [v for arr in mesh.cell_data["area"] for v in arr]
        if len(flat) == grid.ne:
            grid.el_area = [int(v) for v in flat]
    return grid


def write_mesh(grid: Grid, path: str, file_format: Optional[str] = None,
               ev: Optional[Sequence] = None) -> str:
    """Write the mesh with ``meshio`` (falls back to the VTK legacy
    writer when meshio is unavailable).

    ``file_format`` is passed to ``mesh.write`` (e.g. ``"vtk"``,
    ``"vtu"``, ``"xdmf"``); when None it is inferred from the file
    extension.  ``ev`` optionally adds a per-element velocity vector
    field.
    """
    mi = _meshio()
    if mi is None:
        from .vector import write_vtk_legacy
        write_vtk_legacy(grid, path, ev)
        return path
    mesh = grid_to_meshio(grid)
    if ev is not None:
        # attach velocity vectors to cell_data
        try:
            import numpy as _np
            vecs = _np.asarray([[vx, vy, 0.0] for vx, vy in ev])
        except ImportError:
            vecs = [[vx, vy, 0.0] for vx, vy in ev]
        mesh.cell_data["velocity"] = [vecs]
    # meshio's default VTK output is binary; the legacy ASCII writer is
    # the format most tools/shells expect from a text .vtk, so ask for
    # it when the format resolves to "vtk".
    fmt = file_format or os.path.splitext(path)[1].lstrip(".") or "vtk"
    kwargs = {}
    if fmt.lower() == "vtk":
        kwargs["binary"] = False
    mesh.write(path, file_format=file_format, **kwargs)
    return path


def read_mesh(path: str) -> Grid:
    """Read any meshio-supported mesh file into a :class:`Grid`.

    Raises ``ImportError`` when meshio is not installed.
    """
    mi = _meshio()
    if mi is None:
        raise ImportError(
            "meshio is required to read " + os.path.basename(path))
    mesh = mi.read(path)
    return meshio_to_grid(mesh)
