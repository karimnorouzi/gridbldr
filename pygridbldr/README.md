# pygridbldr

A Python port of **GRID BUILDER** — a 2-D (plan-view or cross-section)
triangular/quadrilateral finite-element mesh generator written by
R. G. McLaren (University of Waterloo) for the
[HydroGeoSphere](https://hydrogeosphere.org) modelling program.

This package re-implements the core mesh-generation algorithms
(boundary-node insertion + advancing-front triangulation) and the file
formats of the original Fortran code, and adds three interchangeable
interior-triangulation engines: **gmsh**, **triangle** (Shewchuk) and a
pure-Python **advancing-front** fallback.

## Structure

| Path          | Purpose                                            |
|---------------|----------------------------------------------------|
| `gridbldr.core`   | mesh data model (`Grid`), geometry helpers, generation engines, file I/O |
| `gridbldr.gui`    | PyQt5 interactive desktop GUI (OpenGL with software-rendering fallback) |
| `demo/`           | digitised boundaries (`.dig`) and sample outputs   |
| `docs/`           | user guide, engine & format docs, API reference    |

## Documentation

See the [`docs/`](docs/index.md) directory: installation, quickstart,
GUI user guide, engine comparison, file formats, API reference,
algorithm internals and development notes.

## Quick start

```bash
pip install -e .[all]        # or: pip install .[gui]
python -m gridbldr.gui.app demo/bnds.dig
```

The GUI uses OpenGL for the mesh view when a usable OpenGL context is
available.  If no OpenGL/GPU is found (headless server, VM, missing
driver), it automatically falls back to a CPU-rendered
(`QPainter`-based) view with the same pan/zoom and selection
features, so the application still runs.

From Python:

```python
from gridbldr.core.grid import Grid, AreaProperties
from gridbldr.core.generator import generate

g = Grid()
outer = [g.add_node(*p) for p in [(0,0),(5000,0),(5000,5000),(0,5000)]]
g.set_outer_boundary(outer)
g.set_area_boundary(1, outer)
g.set_area_props(1, AreaProperties(elength=400.0))
generate(g, engine="gmsh")     # or "triangle" / "advancing_front" / "auto"
print(g.nn, "nodes", g.ne, "elements")
```

Analysis modules (ports of the Fortran `vector.f90`, `basin.f90`,
`rivers.f90`) are available too:

```python
from gridbldr.core.vector import calc_velocity, save_evec_ascii
from gridbldr.core.basin import delineate_basins
from gridbldr.core.quality import quality_stats
from gridbldr.core.meshio_io import write_mesh

g.nprop = [g.y[i] for i in range(g.nn)]     # a head surface
ev = calc_velocity(g)                       # per-element velocities
save_evec_ascii("out.evec.vel", ev)
seeds, basin_num, exits = delineate_basins(g)
print(quality_stats(g))                     # mesh quality summary
write_mesh(g, "mesh.vtk")                   # meshio / VTK export
```

## Engines

| engine           | notes                                                            |
|------------------|------------------------------------------------------------------|
| `gmsh` (default) | high-quality graded meshes; supports nested holes & multiple areas |
| `triangle`       | Shewchuk's program via PSLG; needs the `triangle` executable     |
| `advancing_front`| pure-Python port of the gridbldr scheme; no external deps        |
| `auto`           | picks gmsh → triangle → advancing_front, whichever is available  |

## Tests

```bash
pytest
```
