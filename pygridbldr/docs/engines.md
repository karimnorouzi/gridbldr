# Mesh generation engines

`triangulate(grid, engine=...)` fills every non-hole area with
triangles.  Three engines are implemented; they differ in mesh quality,
feature support and external dependencies.

| | gmsh | triangle | advancing_front |
|---|---|---|---|
| Implementation | gmsh python-module or executable | Shewchuk's `triangle` binary | pure Python |
| Dependency | `pip install gmsh` | `triangle` executable on PATH | none |
| Mesh quality | very high (graded) | high | good (regular structured grid-builder style) |
| Nested holes | ✅ | ✅ | ❌ fills single loops |
| Multiple areas / shared segments | ✅ | ✅ | ✅ |
| Per-area element length | ✅ (Box fields) | ✅ (-a max area) | ✅ (advancing front) |
| Grading / stretch | partial (background fields) | via max-area | ✅ inherited from gridbldr |
| Thread-safe | ❌ main thread only | ✅ subprocess | ✅ |
| Default selection (`auto`) | 1st | 2nd | 3rd |

## Advancing-front (default fallback)

A faithful pure-Python port of the gridbldr `gen_convex` scheme
(`gen2.f90:914`).  It walks a circular *front* of boundary nodes,
clipping triangles (`nng_0`), inserting one (`nng_1`) or two (`nng_2`)
refinement nodes, and recovering from stagnation (`fix_stuck`).  All
angles, overlap checks (`check_olap`), node-drop grading and the
stretched node generation (`gen_node`) mirror the original Fortran
subroutines line-for-line.

Strong points: no dependencies, deterministic, produces the
grid-builder-style meshes the original program users expect.

Limitations: it fills each area as a **single simply-connected loop**;
a hole must be expressed as area topology (a split/cut), not as a nested
loop.  For true annulus holes use gmsh or triangle.

## gmsh (default when available)

Uses the gmsh python module's planar Delaunay mesher.  Every boundary
point gets an explicit mesh size from its area's element length — this
is *required* for hole boundary points (gmsh errors with
"Wrong mesh element size lc = 0" otherwise).  Per-area Box background
fields further control interior grading.

The gmsh python module must run on the **main interpreter thread** (it
installs a SIGINT handler), so the GUI runs this engine synchronously
with a modal progress dialog.

## triangle (Shewchuk)

Writes a PSLG `.poly` file (boundary points, segments, hole points,
region markers with max-area per fill area) and runs
`triangle -p -q -a -A`.  The `-a` max-area value is derived from the
target edge length using the area of an equilateral triangle of that
side: `A = √3/4 · elength²`.

Key implementation details that matter:

- **Region markers must avoid holes.**  A marker dropped inside a hole
  makes triangle fill only the hole region — `_region_point` indents the
  fill polygon and subtracts holes (via shapely) so the marker always
  lands in the fill.
- Shared internal segments are given in the PSLG so triangle never
  crosses them; the element region attribute becomes the area number.

## Choosing an engine

```python
triangulate(grid, engine="auto")             # recommended
triangulate(grid, engine="gmsh")
triangulate(grid, engine="triangle")
triangulate(grid, engine="advancing_front")
```

`auto`:

1. gmsh if importable
2. triangle if the executable is on PATH
3. advancing_front
