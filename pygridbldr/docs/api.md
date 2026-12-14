# API reference

## Package layout

```
gridbldr/
  core/
    grid.py        Grid, AreaProperties, GridGenerationError
    geometry.py    int_angle, point_in_polygon, segments_intersect, ...
    generator.py   generate_boundary_nodes, triangulate, generate
    iofmt.py       read_dig/write_dig, gendat, .grd binary, 2dm, grok, tecplot
    vector.py      MProps, read_mprops, calc_velocity, evec/.fld/VTK/quiver
    basin.py       find_sub_basins, nodes_to_basins, search_basin_exit_elev, ...
    river.py       read_reach/save_reach, cseg_2_reach, HEC2 cross sections
    quality.py     element_areas, aspect_ratios, angles, skewness, quality_stats
    meshio_io.py   grid<->meshio, write_mesh/read_mesh (VTK legacy fallback)
    fielddata.py   FieldData (.fld scatter points)
    raster.py      Raster (.asc/.e00)
    krige.py       kriging, semivariogram fitting
    bc.py          boundary conditions, sfunc/ltg3/flux outputs
    wells.py       well files, make/refine wells
    editing.py     trim/refine elements, relax, transform nprop/eprop
    checks.py      zero-area elements, closest node pairs, .chk files
    overlay.py     .ovr overlay files
  gui/
    app.py         run(), main()
    mainwindow.py  MainWindow, _GenerateWorker
    meshwidget.py  MeshWidget (OpenGL view), opengl_available(), create_mesh_view()
    softmesh.py    SoftMeshWidget (CPU/QPainter fallback view)
    panels.py      AreaPropertiesPanel, SelectionPanel
```

## `gridbldr.core.grid`

### class `Grid(plan_view=True)`

The mesh data model.  Node and element numbers are **1-based**; the
underlying Python lists are 0-based so `grid.x[node-1]` is node
`node`'s x coordinate.

Attributes:

| Attribute | Type | Meaning |
|---|---|---|
| `x`, `y` | `List[float]` | node coordinates |
| `node_flag` | `List[int]` | bit flags (`out_bndy=10`, `any_bndy=11`) |
| `bc_1..3` | `List[float]` | boundary-condition values |
| `in_` | `List[List[int]]` | element connectivity (3 × 1-based node) |
| `el_area` | `List[int]` | element → area number |
| `eprop` | `List[float]` | element property |
| `nprop` | `List[float]` | node property (e.g. elevation) |
| `obn` | `List[int]` | outer boundary (closed: `obn[0] == obn[-1]`) |
| `bn` | `List[List[int]]` | per-area boundaries (each closed) |
| `hole` | `List[bool]` | area is a hole (not filled) |
| `elength` | `List[float]` | target edge length per area |
| `y_elength` | `List[float]` | target edge length y (cross-sections) |
| `stretch_factor` | `List[float]` | grading factor per area |
| `ndrop_rate` | `List[int]` | node-drop rate per area |
| `plot_area` | `List[bool]` | visibility flag |

Properties: `nn` (nodes), `ne` (elements), `area` (count),
`xmin/xmax/ymin/ymax`, `bounds()`.

Methods:

- `add_node(x, y, flag=0, bc1=0, bc2=0, bc3=0) -> int` — append a node,
  return its 1-based number.
- `add_element(n1, n2, n3, area=1) -> int` — append a triangle.
- `set_outer_boundary(node_list)` — set `obn` from 1-based numbers
  (closes the loop).
- `set_area_boundary(area, node_list)` — set/birth the boundary of
  `area` (creates default props if needed; closes the loop).
- `set_area_props(area, AreaProperties)` — set mesh parameters.
- `area_polygon(area) -> (px, py)` — vertex lists for an area.
- `outer_polygon() -> (px, py)` — outer boundary polygon.
- `in_area(area, px, py) -> bool` — point-in-area test (crossing number).
- `in_ob(px, py) -> bool` — point inside the **outer boundary**.
- `calc_segments() -> list[(n1,n2,a1,a2)]` — boundary segments; a shared
  segment yields `a1, a2` both set, an outer-only segment `a2 == 0`.
- `stats() -> dict` — `nn`, `ne`, `area`, `xmin..ymax`, `nseg`, `nobn`.
- `nprop_at(inode) -> float` — node property value.

### dataclass `AreaProperties`

| Field | Default | Meaning |
|---|---|---|
| `elength` | 200.0 | target element length (x) |
| `y_elength` | 200.0 | target element length (y) |
| `stretch_factor` | 2.0 | grading / stretching |
| `ndrop_rate` | 1 | node drop rate |
| `hole` | False | do not fill with elements |

### exception `GridGenerationError(RuntimeError)`

Raised for invalid grids and failed generation.

## `gridbldr.core.geometry`

| Function | Description |
|---|---|
| `int_angle(x1,y1,x0,y0,x2,y2) -> float` | interior angle at `(x0,y0)` in degrees, faithful port of `gen2.f90` `int_angle` (may return the exterior 180–360 angle depending on winding) |
| `point_in_polygon(px,py,poly_x,poly_y) -> bool` | crossing-number test (closed polygon) |
| `segments_intersect(ax1,ay1,ax2,ay2, bx1,by1,bx2,by2, olap=0.0) -> bool` | segment intersection (port of `check_olap`) |
| `segment_length(x1,y1,x2,y2) -> float` | Euclidean length |
| `polygon_area(poly_x,poly_y) -> float` | signed area (positive = CCW) |
| `polygon_is_clockwise(poly_x,poly_y) -> bool` | orientation helper |

## `gridbldr.core.generator`

Two-stage generation:

1. `generate_boundary_nodes(grid, progress=None)` — subdivide boundary
   segments so each is ≤ local element length (port of
   `gen_uni_bnodes`, `gen2.f90:741`).  Honours the stretching factor and
   the smaller of the two area element lengths for shared segments.

2. `triangulate(grid, progress=None, engine="auto")` — fill every
   non-hole area.  `engine` in `{"auto","gmsh","triangle",
   "advancing_front"}`.  `auto` picks gmsh → triangle →
   advancing_front.

Convenience:

- `generate(grid, progress=None, engine="auto")` — runs both stages and
  returns the grid.  Validates the grid (areas present, outer boundary
  set, enough boundary nodes).
- `_node_set(grid, area) -> set` — boundary node numbers of an area.
- `_interior_point(grid, area) -> (x, y)` — a point strictly inside an
  area.
- `_region_point(grid, area, hole_areas) -> (x, y)` — a point inside
  the fill area and outside every hole (used for triangle region
  markers).

## `gridbldr.core.iofmt`

| Function | Purpose |
|---|---|
| `read_dig(path, grid=None) -> Grid` | read a digitised boundary |
| `write_dig(grid, path, area=1)` | write an area boundary as `.dig` |
| `save_gendat(grid, path)` | write `.gen` control file |
| `read_gendat(path) -> Grid` | read `.gen` |
| `save_grid_binary(grid, prefix)` | native `.grd/.xyc/.in3/...` |
| `read_grid_binary(prefix) -> Grid` | read native binary format |
| `write_2dm(grid, path, quads=False)` | GMS mesh |
| `read_2dm(path) -> Grid` | read GMS mesh |
| `write_grok(grid, prefix, layer_elev=None, nprop_name="elevation")` | HydroGeoSphere input |
| `write_tecplot(grid, path, quads=False, prop=None)` | Tecplot ASCII |
| `default_extension(fmt)` | format → file extension |

## `gridbldr.core.vector`

Material properties, per-element velocities and vector outputs (ports of
`vector.f90`).

| Function / class | Description |
|---|---|
| `MProps` | parsed HGS `mprops` file; `kxx/kyy/kzz/por` indexed by material number, `.materials`, `.conductivity(mat)`, `.porosity(mat)` |
| `read_mprops(path) -> MProps` | parse an HGS `*.mprops` material file |
| `calc_velocity(grid, mprops=None, darcy=True, k_default=1e-6, n_default=0.3, head_at=None) -> List[(vx,vy)]` | per-element Darcy (or pore) velocity; `head_at(node)` overrides head lookup |
| `save_evec_ascii(path, ev, name=...)` / `read_evec_ascii(path, grid=None)` | GRID BUILDER `.evec.<name>` ascii format |
| `vectors_to_fld(grid, ev, path, name=...)` | write HGS-compatible `.fld` files (magnitude + `_vx`/`_vy` components) |
| `write_vtk_legacy(grid, path, ev=None, varname=...)` | pure-Python VTK legacy writer (no dependencies) |
| `write_vtk(grid, path, ev=None, varname=...)` | meshio-based VTK/VTU/… export, legacy fallback |
| `write_quiver_png(grid, ev, path, title=..., color_by=...)` | matplotlib quiver plot (skipped gracefully when matplotlib missing) |

## `gridbldr.core.basin`

Topographic basin delineation and drainage analysis (ports of
`basin.f90`).

| Function | Description |
|---|---|
| `find_sub_basins(grid) -> List[int]` | node numbers of the nprop local minima (basin seeds) |
| `nodes_to_basins(grid, seeds, chosen=None) -> List[int]` | steepest-descent assignment of every node to a basin (0 = chosen outlet) |
| `search_basin_exit_elev(grid, basin_num, seeds, chosen=None) -> Dict[int, (exit_elev, drains_to, drain_node)]` | iterative spill/exit analysis with basin merging |
| `nprop_from_basin_exit_elev(grid, basin_num, exit_elev) -> None` | raise nprop to the basin exit elevation (ponding) |
| `delineate_basins(grid, chosen=None) -> (seeds, basin_num, exits)` | one-call convenience wrapper |
| `basin_summary(grid, basin_num) -> Dict[int, dict]` | per-basin node count / min / max / mean nprop |

## `gridbldr.core.river`

Reach files and HEC-RAS cross sections (ports of `rivers.f90`).

| Function / class | Description |
|---|---|
| `read_reach(path) -> (name, [(node, length), ...])` | read a `.reach.<name>` file |
| `save_reach(path, name, rows)` | write a `.reach` file |
| `cseg_2_reach(segments, start=None) -> List[int]` | assemble an ordered chain from unordered stream segments |
| `Hec2Section` | one HEC-RAS cross-section (`station`/`elev`, `stchl`/`stchr`, `xlch`, `.thalweg()`, `.min_elev()`) |
| `read_hec2_data(path) -> List[Hec2Section]` | parse `.HEC2` `X1`/`GR` rows |
| `xs_elev(sec, dist) -> float` | interpolate bed elevation along a section |
| `calc_gradient_vector(secs) -> [(dx, dl), ...]` | per-reach station shift / length |

## `gridbldr.core.quality`

NumPy-vectorised mesh-quality metrics (pure-Python fallbacks included,
so they work with just the stdlib).

| Function | Description |
|---|---|
| `element_areas(grid, signed=False)` | per-element (signed) area |
| `aspect_ratios(grid)` | longest-edge / smallest-height (≥ 1) |
| `min_angles(grid)` / `max_angles(grid)` | per-element angles in degrees |
| `skewness(grid)` | equilateral-skew metric (1 = ideal) |
| `delaunay_quality(grid)` | fraction of edges satisfying the Delaunay criterion |
| `quality_stats(grid) -> dict` | one-call `{ne, min_area, max_area, mean_area, min_angle, max_angle, min_skew, mean_skew, aspect_ratio_95, delaunay}` |

## `gridbldr.core.meshio_io`

Optional `meshio` bridge for reading/writing many mesh formats.

| Function | Description |
|---|---|
| `meshio_available() -> bool` | `True` when meshio imports |
| `grid_to_meshio(grid) -> meshio.Mesh` | convert a `Grid` to a meshio mesh |
| `meshio_to_grid(mesh, grid=None) -> Grid` | convert a meshio mesh back to a `Grid` |
| `write_mesh(grid, path, file_format=None, ev=None)` | write any meshio format; falls back to `write_vtk_legacy` when meshio is missing |
| `read_mesh(path) -> Grid` | read a meshio-supported file (raises `ImportError` without meshio) |

## `gridbldr.gui`

- `app.run(grid=None, argv=None) -> int` — start the GUI.
- `app.main()` — CLI entry point (`pygridbldr` script).
- `mainwindow.MainWindow(grid=None)` — top-level window; owns the
  `view` (mesh view widget), the `area_panel` and `sel_panel` docks,
  the engine combo and status bar.  `generate_mesh()` starts generation
  in a worker thread (or main thread for gmsh).
- `meshwidget.opengl_available() -> bool` — probe that actually creates
  an off-screen OpenGL context and compiles the mesh shaders; returns
  `False` when OpenGL cannot be used.
- `meshwidget.create_mesh_view(parent=None) -> (backend, widget)` —
  returns `("gl", MeshWidget)` when OpenGL is usable, otherwise
  `("soft", SoftMeshWidget)`.  This is what `MainWindow` uses, so
  OpenGL is optional.
- `meshwidget.MeshWidget` — QOpenGLWidget implementing pan/zoom,
  colour-buffer picking and rubber-band selection.
- `softmesh.SoftMeshWidget` — CPU-rendered (`QPainter`) fallback with
  the same public API and geometric (point-in-triangle/nearest-node)
  picking; used automatically when OpenGL is unavailable.
- `panels.AreaPropertiesPanel` / `panels.SelectionPanel` — side docks.
