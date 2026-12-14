# pygridbldr documentation

pygridbldr is a Python port of **GRID BUILDER**, an interactive 2-D
finite-element mesh generator written by R. G. McLaren (University of
Waterloo) for the HydroGeoSphere (HGS) modelling environment.

This documentation covers:

| Section | Purpose |
|---|---|
| [Installation](installation.md) | Requirements and how to install |
| [Quickstart](quickstart.md) | Generate your first mesh in a few lines |
| [User guide](user-guide.md) | The interactive desktop GUI |
| [Engines](engines.md) | gmsh / triangle / advancing-front comparison |
| [File formats](file-formats.md) | `.dig`, `.gen`, `.grd`, `.2dm`, `.grok`, Tecplot |
| [API reference](api.md) | `Grid`, geometry, generation and I/O functions |
| [Algorithm](algorithm.md) | Boundary-node insertion and triangulation internals |
| [Development](development.md) | Running tests, extending the code |

## Feature overview

- **Three interchangeable interior-triangulation engines:**
  - `gmsh` (default, highest quality, graded meshes)
  - `triangle` (Shewchuk's program via a PSLG)
  - `advancing_front` (pure-Python port of the gridbldr scheme,
    no external dependencies)
- **Multi-area meshes** with shared internal boundaries.
- **Holes** (nested boundaries) for gmsh and triangle.
- **Boundary-node insertion** honouring local element length and
  stretching/grading factors (faithful port of `gen_uni_bnodes`).
- **Interactive PyQt5 GUI** with pan/zoom, element and node selection,
  area-property editing, and progress reporting.  The mesh view uses
  OpenGL when available and automatically falls back to software
  rendering (`QPainter`) when no OpenGL/GPU is available, so the GUI
  runs on headless servers and VMs too.
- **File I/O** for all GRID BUILDER formats and common export targets
  (GMS `.2dm`, HydroGeoSphere `.grok`, Tecplot), plus an optional
  `meshio` bridge for VTK/VTU/XDMF and other mesh formats (with a
  pure-Python VTK legacy writer as fallback).
- **Velocity analysis** — HGS `mprops` material files, per-element Darcy
  / pore velocities, `.evec` ascii, HGS `.fld` field files, VTK export
  and matplotlib quiver plots (ports of `vector.f90`).
- **Topographic basin delineation** — local-minima seeds, steepest-
  descent basin assignment, exit-elevation / drainage analysis, ponding
  via `nprop` raising (ports of `basin.f90`).
- **River / channel tools** — `.reach` files, automatic segment chains,
  HEC-RAS `.HEC2` cross sections with thalweg and gradient helpers
  (ports of `rivers.f90`).
- **Mesh-quality metrics** — per-element areas, angles, aspect ratios,
  skewness and Delaunay quality (NumPy-vectorised, stdlib fallback).

## Data model in one paragraph

At its core a mesh is a [`Grid`](api.md#gridbldrcoregridgrid) object
holding parallel lists of node coordinates, a list of triangular
elements (1-based connectivity), per-element area numbers, and per-area
boundary loops.  Boundary topology (the *outer boundary* `obn` and each
*area boundary* `bn[a]`) is kept separate from the generated interior
mesh so it can be re-meshed any number of times.
