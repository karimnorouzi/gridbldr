# Development

## Layout

```
pygridbldr/
  gridbldr/
    __init__.py     package banner, __version__
    core/
      grid.py       data model
      geometry.py   geometry helpers
      generator.py  generation engines
      iofmt.py      file I/O
      vector.py     mprops, velocity, evec/fld/VTK/quiver
      basin.py      basin delineation, exit elevations
      river.py      reach files, HEC2 cross sections
      quality.py    mesh-quality metrics
      meshio_io.py  meshio bridge / VTK export
    gui/
      app.py        run()/main()
      mainwindow.py main window + worker thread
      meshwidget.py OpenGL view + opengl_available()/create_mesh_view()
      softmesh.py   software-rendering fallback view
      panels.py     dock panels
  demo/             example .dig files and gridbldr outputs
  docs/             this documentation
  tests/            pytest suite
  pyproject.toml
  README.md
```

The original Fortran sources live in `../gridbldr/src/` (this
repository's sibling tree) and are referenced throughout the code and
docs (`gen2.f90`, `pnpoly.f90`, `cuts.f90`, `gendat.f90`,
`vector.f90`, `basin.f90`, `rivers.f90`, ...).

## Running the tests

```bash
python -m pytest tests/ -q
```

120 tests (2 skipped when optional engines are missing) cover: the
`Grid` model, geometry helpers, all three generation engines
(parameterised — engines present on the machine are collected
automatically), the hole / multi-area / demo regression cases, file-I/O
round-trips, and the newer analysis modules (vector / basin / river /
quality / meshio bridge).  The hole-area and triangle-regression tests
also respect engine availability (they skip rather than fail when gmsh /
triangle are not installed).

## Adding an engine

1. Add a `_tri_<name>(grid, fill_areas, hole_areas, progress)` function
   in `generator.py` that fills `grid.in_` / `grid.el_area` / appends
   interior nodes.
2. Add the engine name to `triangulate()`'s dispatch and the `auto`
   fallback chain.
3. Update the `AVAILABLE` list in `tests/test_generator.py` and add a
   case to the engine parameterisation.

Reminder: interior node numbering must be **appended after** the boundary
nodes, and elements are 1-based triangles `(n1, n2, n3)`.

## GUI internals

- The `MeshWidget` is a `QOpenGLWidget` rendering 2-D orthographic
  projections through OpenGL.  Selection is done by colour-buffer
  picking (`pick_at`): candidates are drawn to an FBO with unique RGB
  ids.
- OpenGL is **optional**.  `meshwidget.opengl_available()` probes by
  creating an off-screen GL context and compiling/linking the mesh
  shaders; `create_mesh_view()` returns `("gl", MeshWidget)` when that
  succeeds and `("soft", SoftMeshWidget)` otherwise.  `MainWindow` only
  uses the factory, so no code outside `meshwidget.py` depends on GL.
- `SoftMeshWidget` (in `softmesh.py`) is a plain `QWidget` painted with
  `QPainter`.  It mirrors the public API of `MeshWidget` (same signals,
  presentation flags and interaction methods) and implements picking
  geometrically, so the OpenGL and software backends are drop-in
  interchangeable.
- Generation runs in a `QThread` via `_GenerateWorker` for the
  subprocess/pure-Python engines.  gmsh (which installs a SIGINT
  handler during `gmsh.initialize()`) is restricted to the main thread
  and runs behind a modal `QProgressDialog` that pumps events.
- `QT_QPA_PLATFORM=offscreen` lets you exercise the GUI headlessly and
  forces the software backend.

## Packaging

`pyproject.toml` declares the package and entry points.  Build a wheel:

```bash
python -m build --wheel --no-isolation -o dist/
```

## Style / conventions

- Pure-Python, stdlib-first; NumPy used in the OpenGL widget and as an
  optional accelerator in `quality.py` (which keeps a pure-Python
  fallback so it still works with just the stdlib).
- Optional third-party packages (`meshio`, `matplotlib`, `shapely`) are
  guarded with `try/except ImportError`; the code degrades gracefully
  (e.g. the meshio bridge falls back to a dependency-free VTK legacy
  writer).
- Type hints on public APIs.
- Docstrings note the Fortran source each routine is ported from —
  keep those up to date when touching the algorithms.
- 1-based node/element numbering everywhere, boundary lists closed.
- The software backend must stay API-compatible with `MeshWidget` so
  the two remain drop-in interchangeable.
