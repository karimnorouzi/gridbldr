# User guide — the desktop GUI

The GUI is a PyQt5 application providing an interactive 2-D view of a
mesh.  The central view is rendered with **OpenGL** when a usable GL
context is available and automatically falls back to **software
rendering** (`QPainter`) otherwise (headless server, VM, missing GPU
driver), so the same features are available everywhere.

![layout: central mesh view, left "Areas" dock, right "Selection"
dock, bottom "Log" dock, top toolbar and bottom status bar]

```
+--------------------------------------------------------------+
|  File  Edit  View            [toolbar]  engine  toggles      |
+--------------------------------------------------------------+
|      |                                        |              |
| Areas|   mesh view (pan/zoom/select)          | Selection    |
| dock |                                        | dock         |
|      |                                        |              |
+--------------------------------------------------------------+
| Log dock                                        |  status bar |
+--------------------------------------------------------------+
```

## Starting

```bash
python -m gridbldr.gui.app [file]
```

`file` may be a `.dig`, `.gen`, `.2dm` or `.grd` file.  Without an
argument an empty grid opens and you can load one via
**File → Open…** (Ctrl+O).

## Viewing and navigation

| Action | Effect |
|---|---|
| **Left-drag** | rubber-band select elements |
| **Right-drag** | pan the view |
| **Mouse wheel** | zoom in/out about the cursor |
| **F** | fit the whole mesh to the window |
| **Ctrl+G** | generate the mesh |

The status bar shows the world coordinates under the cursor and a live
summary (nodes / elements / areas / bounds).

### View toggles

The toolbar and **View** menu offer checkboxes:

- **elements** — filled triangles (one colour per area, or a single
  user-selected colour)
- **edges** — triangle edges
- **nodes** — boundary node markers
- **area boundaries** — coloured area-boundary loops
- **outer boundary** — magenta outer-boundary loop
- **colour by area** — colour elements per area number

## Selecting

- **Click** an element to select it.
- **Drag** a rubber band to select every element whose bounding box
  intersects the rectangle.
- **Ctrl+click / Ctrl+drag** toggles the selection instead of replacing it.
- **Right-click** selects the nearest node (Ctrl+right-click toggles).
- **Clear selection** in the **Edit** menu, or select nothing else.
- **Delete / Backspace** removes the selected elements (**Edit →
  Delete selected elements**).

Selection uses **colour-buffer picking** in the OpenGL backend (each
candidate element is drawn with a unique RGB id into an off-screen
framebuffer and the value under the cursor is read back) and
**geometric picking** (point-in-triangle / nearest node) in the
software backend.  Both stay fast on large meshes.

The **Selection** dock lists the current node and element selections and
updates live.

## Area properties

The **Areas** dock edits the mesh-generation parameters of each area:

- **element length** — target edge length (drives both boundary-node
  spacing and the interior mesh resolution)
- **stretch factor** — grading towards interior nodes
- **node drop rate** — how often a refinement step drops a node
- **hole** — mark the area as a hole (not filled)

Changing a value marks the view dirty; re-generate with Ctrl+G to see
the effect.

## Generating a mesh

The toolbar has an engine combo box:

- **auto** — picks the best available engine (gmsh → triangle →
  advancing_front); off the main thread this maps to `triangle` (see
  below)
- **gmsh** — runs synchronously on the main thread (the gmsh python
  module requires the main interpreter); a modal progress dialog is
  shown
- **triangle** — runs in a background thread using the `triangle`
  executable
- **advancing_front** — pure-Python, runs in a background thread

Progress is reported in the status bar and the Log dock.
`generate` is re-entrant: re-meshing replaces the interior while
preserving boundary nodes.

## Files

The **File** menu provides:

- **Open…** (Ctrl+O) — `.dig`, `.gen`, `.2dm`, `.grd`
- **Generate mesh** (Ctrl+G)
- **Save…** (Ctrl+S) — `.gen` or `.dig`
- **Export .2dm…** — GMS mesh
- **Export VTK / mesh…** — VTK/VTU (or any meshio format) via the
  meshio bridge; falls back to a pure-Python VTK legacy writer
- **Data files** — field data, rasters, and nprop/eprop/chosen-node
  read/save
- **Quit** (Ctrl+Q)

### Importing GIS shapefiles

The **File → Import** submenu can read ESRI shapefiles (and any format
GeoPandas supports, e.g. `.gpkg` / `.geojson` / `.json`):

- **Shapefile boundary…** — loads a polygon shapefile.  The first
  polygon's exterior ring becomes the outer boundary (area 1); any
  interior rings become hole areas; each further polygon becomes an
  internal area boundary (multi-area / annulus meshes).
- **Shapefile stream/river…** — loads a line shapefile into the
  *current* mesh.  Each polyline is interpolated onto the domain as a
  **cut** — an internal mesh-refinement line (see `core.cuts`) that
  splits the area boundaries, so the generated mesh conforms to the
  stream.
- **Shapefile boundary + stream…** — one step for both files.

Coordinate handling: shapefiles are almost always in a geographic
(lon/lat) or projected CRS while the mesh generators expect plain
Cartesian metres.  The importer automatically **reprojects to the UTM
zone nearest the data centroid** (or you can pass `target_epsg` in the
API) so element lengths are in metres.  After importing, press
**Ctrl+G** to generate the mesh; the stream lines act as internal
refinement constraints (each crossing point is inserted into the area
boundary).  The stream lines can also be written as a `.reach` file for
the **River** analysis tools via `shp_io.write_reach_file`.

## Analysis menus

The **Edit** menu groups the analysis tools ported from the Fortran
sources:

- **Velocity** — read an HGS `*.mprops` material file, compute
  per-element Darcy/pore velocities from the nprop head surface, save
  `.evec` ascii or HGS `.fld` field files, export the mesh (+ vectors)
  to VTK, or render a matplotlib quiver PNG.
- **Basins** — delineate topographic basins from the nprop surface
  (optionally using the selected nodes as outlets), print per-basin
  summaries and exit/drainage elevations, and raise nprop to the basin
  exit elevation (ponding).
- **River** — read/save `.reach` files, read HEC-RAS `.HEC2` cross
  sections, **project the cross sections onto a digitised reach** (the
  chosen boundary nodes), **assign interpolated bed elevations to the
  grid nprop** from the sections, and assemble a chain from selected
  stream segments.
- **Quality** — compute mesh-quality statistics (angles, aspect, skew,
  areas) and write a text report.

## Notes

- The GUI runs the expensive engines off the UI thread where possible;
  gmsh (which installs a SIGINT handler and must live on the main
  thread) is run synchronously with a pumping progress dialog.
- OpenGL is optional: if no usable GL context can be created the app
  automatically switches to the software (`QPainter`) renderer.  To
  force the choice for testing, use `QT_QPA_PLATFORM=offscreen`
  (switches to the software backend) or start with a real display
  (uses OpenGL).
