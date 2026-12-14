# Quickstart

## Generate a mesh from Python

The simplest complete example — a 5 km square with a uniform target
edge length of 400 m:

```python
from gridbldr.core.grid import Grid, AreaProperties
from gridbldr.core.generator import generate

g = Grid()
outer = [g.add_node(*p) for p in [(0, 0), (5000, 0),
                                  (5000, 5000), (0, 5000)]]
g.set_outer_boundary(outer)
g.set_area_boundary(1, outer)
g.set_area_props(1, AreaProperties(elength=400.0))

generate(g, engine="gmsh")     # or "triangle" / "advancing_front" / "auto"
print(g.nn, "nodes", g.ne, "elements")
```

`generate()` runs both stages:

1. **boundary-node generation** — subdivides boundary segments so every
   segment is shorter than the local element length;
2. **triangulation** — fills the interior with triangles using the
   chosen engine.

## The engine parameter

```python
generate(g, engine="auto")             # gmsh -> triangle -> advancing_front
generate(g, engine="gmsh")             # explicit engine (default for auto)
generate(g, engine="triangle")         # Shewchuk's program
generate(g, engine="advancing_front")  # pure-Python, always available
```

See [Engines](engines.md) for a comparison.

## Progress reporting

Pass a callback to track progress (the GUI does exactly this):

```python
def progress(pct, msg):
    print(f"{pct:3d}%  {msg}")

generate(g, engine="gmsh", progress=progress)
```

## Reading a digitised boundary

GRID BUILDER projects typically start from a `.dig` file:

```python
from gridbldr.core.iofmt import read_dig
from gridbldr.core.generator import generate

g = read_dig("demo/bnds.dig")
print("vertices:", g.nn)
generate(g, engine="auto", progress=lambda p, m: None)
```

## Writing meshes out

```python
from gridbldr.core import iofmt

iofmt.write_2dm(g, "mesh.2dm")                 # GMS / Aquaveo
iofmt.write_grok(g, "mygrid")                  # HydroGeoSphere
iofmt.write_tecplot(g, "mesh.dat")             # Tecplot ASCII
iofmt.write_dig(g, "area.dig")                 # GRID BUILDER boundary
iofmt.save_gendat(g, "mesh.gen")               # GRID BUILDER control
iofmt.save_grid_binary(g, "mesh")              # native .grd/.xyc/.in3/...
```

## A multi-area example

Two fill areas sharing an internal boundary:

```python
g = Grid()
for x, y in [(0, 0), (5000, 0), (5000, 2500), (5000, 5000),
             (0, 5000), (0, 2500)]:
    g.add_node(x, y)
g.set_outer_boundary([1, 2, 4, 5])
g.set_area_boundary(1, [1, 2, 3, 6])     # lower rectangle
g.set_area_boundary(2, [6, 3, 4, 5])     # upper rectangle
g.set_area_props(1, AreaProperties(elength=400.0))
g.set_area_props(2, AreaProperties(elength=300.0))
generate(g, engine="gmsh")
```

Each area gets its own target element length; the shared segment
3–6 is respected by every engine so elements never cross it.

## An example with a hole

```python
g = Grid()
outer = [g.add_node(*p) for p in [(0, 0), (5000, 0),
                                  (5000, 5000), (0, 5000)]]
g.set_outer_boundary(outer)
g.set_area_boundary(1, outer)
g.set_area_props(1, AreaProperties(elength=400.0))

inner = [g.add_node(*p) for p in [(1000, 1000), (1000, 4000),
                                  (4000, 4000), (4000, 1000)]]
g.set_area_boundary(2, inner)
g.hole[1] = True
g.set_area_props(2, AreaProperties(elength=500.0, hole=True))

generate(g, engine="gmsh")     # or "triangle"
```

Holes are declared by setting `hole[fill_area] = True`; the hole area's
own boundary becomes a nested "missing" region inside the fill area.

## Starting the GUI

```bash
python -m gridbldr.gui.app demo/bnds.dig
```

or after installation: `pygridbldr demo/bnds.dig`.  See the
[user guide](user-guide.md).
