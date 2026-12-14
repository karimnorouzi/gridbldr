# File formats

pygridbldr reads and writes the formats of the original GRID BUILDER
plus common export targets.  All node and element numbering is 1-based,
as in the Fortran program.

## `.dig` — digitised boundaries

The classic input.  A title, a plan-view flag, a terminator
(`xstop ystop`), then the outer boundary as `x y` pairs, followed by
any number of cut boundaries, each also terminated by `xstop ystop`.

```
 Example problem
 .true.
 -999.0   -999.0
 1019.023      49.40586
 12296.277      1020.05
 ...
 -999. -999.
 -5.436189      4236.092
 ...
 -999. -999.
```

The outer boundary becomes area 1; further closed loops are cut
boundaries.  `read_dig` loads the outer boundary; `write_dig` writes any
area boundary as a `.dig`.

## `.gen` — mesh generation control

A text file describing the problem plus per-area generation parameters
(`save_gendat` / `read_gendat`).  Layout:

```
<title>
 <nn>  <area>
 T/F                     plan view (T) or cross-section (F)
 <xmin> <xmax> <ymin> <ymax>
 1.0                     scr_ratio
 0.0                     segl_user
 <x1> <y1>
 <x2> <y2>
 ...                     (nn nodes)
 <onbn>                  number of outer-boundary nodes
 <obn list>              outer boundary node numbers (closed)
 <nbn_max>
 per area:
   <elength> [<y_elength>]   (y_elength only for cross-section)
   <stretch_factor>
   <ndrop_rate>
   T/F                    hole flag
   <nbn>
   <bn list>              area boundary node numbers (closed)
```

## `.grd` / `.xyc` / `.in3` / `.seg` / `.gbc` / `.ean` / `.bni` — native binary

GRID BUILDER's native save format.  `save_grid_binary(grid, prefix)`
writes a text header `prefix.grd` plus sequential unformatted Fortran
companion files (`xyc` coordinates, `in3` element connectivity, `seg`
segments, `gbc` node flags, `ean` element-area numbers, `bni` boundary
node incidence).  `read_grid_binary(prefix)` reloads them.

## `.2dm` — GMS mesh

Aquaveo GMS triangle mesh (also read/written by many other tools):

```
MESH2D
T1 Written by Grid Builder (pygridbldr)
T3 GMS finite element grid
E3T 1 3 1 2 1
ND 1 0.00000000000000000e+00 0.00000000000000000e+00 0.00000000e+00
```

- `E3T <id> <n1> <n2> <n3> <area>` — triangle
- `E4Q <id> <n1> <n2> <n3> <n4>` — quad (split into two triangles on
  read; `write_2dm(..., quads=True)` merges triangle pairs)
- `ND <id> <x> <y> <z>` — node

## `.grok` / `.mprops` / `.xyc` / `.in3` / `.ean` — HydroGeoSphere

`write_grok(grid, prefix)` emits a minimal but valid 2-D HGS input:

- `prefix.grok` — `GENERAL GRID` block referencing the files below
- `prefix.xyc` — node coordinates (+ elevation if `nprop` set)
- `prefix.in3` — element connectivity
- `prefix.ean` — element → area (material) numbers
- `prefix.mprops` — a starter material file

## Tecplot

`write_tecplot(grid, path)` writes a Tecplot ASCII FE-mesh zone:

```
VARIABLES=, "X", "Y", "Z"
ZONE T="mesh",F=FEPOINT,ET=TRIANGLE,N=...,E=...
```

`quads=True` merges triangle pairs into `QUADRILATERAL` zones and
`prop` selects the Z variable.

## `.evec.<name>` — element velocity vectors

`save_evec_ascii(path, ev, name=...)` writes GRID BUILDER's ascii
velocity format: a title line, then all `vx vy` pairs on one line.
`read_evec_ascii` parses it back (optionally with the trailing
`nvx nvy vscale ascii` plot-parameter line).

## `.fld` — HGS field files

`vectors_to_fld(grid, ev, path, name=...)` writes HGS-compatible field
files: `path` (velocity magnitude at each element centroid), plus
`base_vx.fld` and `base_vy.fld` for the two components.

## `.reach.<name>` / `.HEC2` — river formats

`save_reach(path, name, rows)` writes a reach file (name line + `node
length` rows) and `read_reach` parses it.  `read_hec2_data(path)` reads
HEC-RAS `.HEC2` cross sections (`X1` / `GR` records) into
`Hec2Section` objects.

## `.vtk` / `.vtu` / meshio formats

`meshio_io.write_mesh(grid, path, ev=None)` exports through the
optional `meshio` package — supporting VTK legacy, VTU (XML),
XDMF, and many others via the file extension.  When meshio is not
installed it falls back to `vector.write_vtk_legacy`, a dependency-free
VTK legacy ASCII writer.

## Extension helper

`default_extension(fmt)` maps a dotted format (`.2dm`, `.gen`, `.grok`,
`.tec`) to the actual file extension.
