"""PyQt5 interactive desktop GUI for pygridbldr.

Provides a 2D interactive view of a :class:`gridbldr.core.grid.Grid`
drawn with OpenGL (through ``QOpenGLWidget``) when a working OpenGL
context is available, and otherwise falling back to CPU rendering with
``QPainter`` (:class:`gridbldr.gui.softmesh.SoftMeshWidget`), so the
GUI runs on machines without a GPU / OpenGL driver (e.g. headless
servers, VMs, remote desktops).

Features:

- pan / zoom navigation and zoom-to-extents
- selection of mesh elements and nodes with the mouse
  (OpenGL color-buffer picking, or geometric picking in the
  software backend)
- highlighting of areas, boundary nodes and the outer boundary
- a side-by-side area-properties editor dock

Use :func:`gridbldr.gui.app.run` or :func:`gridbldr.gui.app.main` to
start the application.
"""

from .app import main, run

__all__ = ["main", "run"]
