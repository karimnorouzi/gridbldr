# Algorithm notes

pygridbldr replicates the two-stage mesh-generation pipeline of the
original GRID BUILDER.  This page describes what happens under the hood,
with pointers to the Fortran sources in `../gridbldr/src/`.

## Stage 1 — boundary-node generation

`generate_boundary_nodes` (port of `gen_uni_bnodes`, `gen2.f90:741`).

For each boundary segment `(n1, n2)` of every area:

1. compute the "size" per node: the minimum of the incident segment
   lengths and the local element lengths;
2. compute length factors `rmu1 = size(n1)/d`, `rmu2 = size(n2)/d`;
3. if both factors are > 0.6 the segment is fine as-is;
4. otherwise insert new nodes walking from both ends towards the
   centre, each step sized `min(elength, rmu·stretch·0.707)`, updating
   every affected boundary list (`update_bnodes`, `gen2.f90:1707`).

The result: every boundary segment is shorter than the local element
length, and side grading follows the stretch factor.  New interior
boundary nodes share the coordinates of existing ones (no duplicates).

## Stage 2 — interior triangulation

### gmsh

1. add all grid nodes as gmsh points (1-based numbering reused);
2. create (deduplicated) lines for every area-boundary segment and a
   curve loop per area;
3. `addPlaneSurface([fill_loop] + hole_loops)` — the fill surface list
   starts with the fill loop and appends hole loops, making gmsh treat
   them as holes;
4. set **explicit point sizes on every boundary point of every area**
   (including holes — omitting hole point sizes triggers gmsh's
   "Wrong mesh element size lc = 0" failure);
5. per-fill-area Box background fields (VIn = elength, VOut = 4×) are
   combined with `Min` for interior grading;
6. mesh, then re-map generated interior nodes back onto the grid and
   add elements per surface (→ area number).

### triangle

1. build a PSLG: boundary points, area segments, hole marker points,
   and a region marker per fill area with
   `maxarea = √3/4 · elength²` (the `-a` flag is a *maximum area*, not
   an edge length);
2. `triangle -p -q -a -A` (planar straight-line graph, quality, area,
   region attributes);
3. parse `.node`/`.ele`, map boundary tags back to grid node numbers,
   append new interior nodes, assign `el_area` from the region
   attribute.

Critical detail: the region marker must lie inside the fill area but
**outside every hole**.  `_region_point` indents the fill polygon
(`buffer(-0.002·perimeter)`), subtracts hole polygons (shapely
`difference`) and takes `representative_point` of the remainder.

### advancing-front

A faithful Python port of `gen_convex` (`gen2.f90:914`).  The front is
a circular linked list of boundary node numbers; a sentinel `sn`
detects a full sweep.  At each node the interior angle determines the
operation (via `int_angle_nng`, `gen2.f90:1615`):

| nng | condition | action |
|---|---|---|
| 0 | `φ ≤ des_angle` (default 110°) | clip triangle `(usn, nd, dsn)` off the front (`nng_0`) |
| 1 | `φ ≤ crit_angle` (150°) | generate one node, add two triangles (`nng_1`) |
| 2 | `φ ≤ 185°` | generate two nodes, add three triangles (`nng_2`) |

Each candidate triangle is overlap-checked against the rest of the
front using `segments_intersect` (port of `check_olap`); failing
checks leave the front unchanged.  When the pointer returns to the
sentinel twice (`stuck`), the desired angle is loosened (+5°, up to
180°) and the aspect ratio reduced, and `fix_stuck`
(`gen2.f90:1427`) inserts two nodes at the stuck vertex.  `nng_1` /
`nng_2` generated nodes must lie inside the outer boundary (`in_ob`,
`pnpoly.f90`) or generation fails.  Node positions come from
`gen_node` (`gen2.f90`): a point on the perpendicular bisector of the
segment, stretched by `elength/side` clamped by `stretch`.

The front closes with 3 or 4 nodes via `_close_triangle` /
`_close_quad` (the latter splitting by interior-angle sums, matching
`gen_convex`'s tail).

## Holes and area topology

The original GRID BUILDER expresses holes as **area topology**: a
"cutoff wall" becomes a new area marked `hole(area)=.true.`
(`cuts.f90:123`), so a fill area is still a single simple loop whose
boundary dips around the obstruction.  The native advancing-front
engine therefore fills each area exactly as a simple polygon.

gmsh and triangle additionally support **nested loop holes** (a
separate area whose boundary lies strictly inside a fill area), which
is the natural way to make an annulus.

## Coordinate conventions

- Nodes and elements are 1-based everywhere.
- Boundary lists are closed (`bn[a][0] == bn[a][-1]`, matching the
  Fortran `bn(area,0)==nbn` wrap convention); `obn[0] == obn[-1]` too.
- Polygons are usually CCW but the engines tolerate either winding.
