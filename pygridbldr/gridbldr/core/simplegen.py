"""Simple structured grid generators for pygridbldr.

Implements the three "simple" grid types from the GRID BUILDER manual
(Chapter 2):

- ``rectangular_grid``        Generate/Rectangular - uniform spacing
- ``rectangular_variable``    Generate/Rectangular - variable spacing
                              (reads x/y grid-line coordinates)
- ``wedge_grid``              Generate/Wedge (radially symmetric)
- ``layered_grid``            Generate/Layered (borehole cross-sections)

All generators produce a triangle mesh.  ``Triangles in pairs`` are
emitted so that ``Edit/Mesh/Treat as rectangles`` in the original
program can merge them (element 1,2  -> rect, 3,4 -> rect, ...).

Node numbering
--------------
Rectangular/wedge grids number nodes starting at the bottom-left hand
corner and moving up the left-most column parallel to the y-axis
(``parallel to Y`` numbering), and then along X.  This mirrors the
Fortran ``rectangular`` routine (gridgen2.f90).
"""
from __future__ import annotations

import math
from typing import List, Optional, Sequence

from .grid import Grid, AreaProperties


def _split_triangle_pair(grid: Grid, a: int, b: int, c: int, d: int,
                         area: int = 1) -> None:
    """Add triangles (a,b,c) and (a,c,d) for the quad (a,b,c,d)."""
    grid.add_element(a, b, c, area)
    grid.add_element(a, c, d, area)


# ======================================================================
# Rectangular grid -- uniform spacing
# ======================================================================
def rectangular_grid(title: str, xmin: float, xmax: float,
                     ymin: float, ymax: float,
                     nx: int, ny: int,
                     number_along_y: bool = True,
                     elength: Optional[float] = None,
                     plan_view: bool = True) -> Grid:
    """Generate a uniform rectangular grid.

    Parameters
    ----------
    title : str                grid title
    xmin, xmax, ymin, ymax : float   domain extents
    nx, ny : int               number of nodes in X and Y
    number_along_y : bool      numbering scheme
    elength : float, optional  if given, defines the (single) area's
                               target element length; otherwise derived
                               from the domain size
    plan_view : bool           plan-view vs cross-section

    Returns
    -------
    Grid with ``nx * ny`` nodes, ``2*(nx-1)*(ny-1)`` triangles and a
    single area.
    """
    if nx < 2 or ny < 2:
        raise ValueError("nx and ny must be at least 2")
    if xmax <= xmin or ymax <= ymin:
        raise ValueError("invalid domain extents")

    g = Grid(plan_view=plan_view)
    g.title[0] = title
    g.plan_view = plan_view

    dx = (xmax - xmin) / (nx - 1)
    dy = (ymax - ymin) / (ny - 1)

    # nodes: numbering up the y-columns (bottom-left column first)
    for i in range(nx):
        x = xmin + i * dx
        for j in range(ny):
            y = ymin + j * dy
            g.add_node(x, y)

    # elements: each cell forms two triangles; quads (1,2,3,4) with
    # 1=bl, 2=tl, 3=tr, 4=br  ->  (1,2,4),(1,4,3) preserving CCW
    for i in range(nx - 1):
        for j in range(ny - 1):
            a = i * ny + j + 1          # bottom-left   (1-based)
            b = a + 1                   # top-left
            c = a + ny + 1              # top-right
            d = a + ny                  # bottom-right
            _split_triangle_pair(g, a, b, c, d, 1)

    if elength is None:
        elength = min((xmax - xmin) / (nx - 1),
                      (ymax - ymin) / (ny - 1))
    outer = list(range(1, ny + 1)) \
        + list(range(ny, nx * ny + 1, ny)) \
        + list(range(nx * ny, (nx - 1) * ny, -1)) \
        + list(range((nx - 1) * ny, 0, -ny))
    # outer is the set of boundary nodes in CCW order
    g.set_outer_boundary(outer)
    g.set_area_boundary(1, outer)
    g.set_area_props(1, AreaProperties(elength=elength,
                                       y_elength=elength,
                                       stretch_factor=1.0,
                                       ndrop_rate=1))
    g._sync_flags()
    return g


# ======================================================================
# Rectangular grid -- variable spacing from .GLINES
# ======================================================================
def read_glines(path: str):
    """Read a .GLINES grid-line file.

    Format::

        NX  5
        x1 x2 x3 x4 x5
        NY  5
        y1 y2 y3 y4 y5

    Returns ``(xs, ys)`` two sorted coordinate lists (1-D arrays of grid
    line positions).
    """
    xs: List[float] = []
    ys: List[float] = []
    mode = None
    with open(path) as f:
        for line in f:
            line = line.strip()
            if not line:
                continue
            up = line.upper()
            if up.startswith("NX"):
                mode = "x"
                continue
            if up.startswith("NY"):
                mode = "y"
                continue
            toks = line.replace(",", " ").split()
            vals = [float(t) for t in toks]
            if mode == "x":
                xs.extend(vals)
            elif mode == "y":
                ys.extend(vals)
            else:
                # tolerate bare numbers without a header
                if not xs or len(vals) == 0:
                    continue
                raise ValueError(
                    ".GLINES data before an NX/NY header")
    if not xs or not ys:
        raise ValueError("invalid .GLINES file (need NX and NY sections)")
    xs.sort()
    ys.sort()
    # eliminate duplicates
    return _dedup(xs), _dedup(ys)


def _dedup(vals: List[float]) -> List[float]:
    out: List[float] = []
    for v in vals:
        if not out or abs(v - out[-1]) > 1.0e-12 * max(1.0, abs(v)):
            out.append(v)
    return out


def rectangular_variable_grid(title: str, xs: Sequence[float],
                              ys: Sequence[float],
                              number_along_y: bool = True,
                              elength: Optional[float] = None,
                              plan_view: bool = True) -> Grid:
    """Generate a rectangular grid with variable spacing.

    ``xs``, ``ys`` are grid-line coordinates (already sorted, strictly
    increasing).  Nodes sit at every (x, y) intersection.

    Note about the "parallel to Y" numbering: valid for grids where
    every X column contains the same number of nodes.
    """
    if len(xs) < 2 or len(ys) < 2:
        raise ValueError("need at least 2 grid lines in each direction")
    nx, ny = len(xs), len(ys)

    g = Grid(plan_view=plan_view)
    g.title[0] = title
    for i in range(nx):
        for j in range(ny):
            g.add_node(xs[i], ys[j])

    for i in range(nx - 1):
        for j in range(ny - 1):
            a = i * ny + j + 1
            b = a + 1
            c = a + ny + 1
            d = a + ny
            _split_triangle_pair(g, a, b, c, d, 1)

    if elength is None:
        dxs = [xs[i + 1] - xs[i] for i in range(len(xs) - 1)]
        dys = [ys[i + 1] - ys[i] for i in range(len(ys) - 1)]
        elength = min(min(dxs), min(dys))

    outer = list(range(1, ny + 1)) \
        + list(range(ny, nx * ny + 1, ny)) \
        + list(range(nx * ny, (nx - 1) * ny, -1)) \
        + list(range((nx - 1) * ny, 0, -ny))
    g.set_outer_boundary(outer)
    g.set_area_boundary(1, outer)
    g.set_area_props(1, AreaProperties(elength=elength,
                                       y_elength=elength,
                                       stretch_factor=1.0,
                                       ndrop_rate=1))
    g._sync_flags()
    return g


# ======================================================================
# Wedge grid
# ======================================================================
def wedge_grid(title: str, inner_radius: float, outer_radius: float,
               theta_min: float, theta_max: float,
               n_radial: int, n_arc: int,
               elength: Optional[float] = None,
               plan_view: bool = True) -> Grid:
    """Generate a wedge-shaped (radially symmetric) grid.

    Parameters
    ----------
    inner_radius, outer_radius : float
    theta_min, theta_max : float      arc span in degrees
    n_radial : int                    number of nodes along the edge
    n_arc : int                       number of nodes along the arc
    """
    if outer_radius <= inner_radius:
        raise ValueError("outer radius must exceed inner radius")
    if n_radial < 2 or n_arc < 2:
        raise ValueError("need at least 2 nodes in each direction")
    if theta_max <= theta_min:
        raise ValueError("invalid arc span")

    g = Grid(plan_view=plan_view)
    g.title[0] = title
    th0 = math.radians(theta_min)
    th1 = math.radians(theta_max)

    # nodes: radial rows (i), arc positions (j)  -- same order as
    # rectangular with y along the arc
    dr = (outer_radius - inner_radius) / (n_radial - 1)
    dth = (th1 - th0) / (n_arc - 1)
    for i in range(n_radial):
        r = inner_radius + i * dr
        for j in range(n_arc):
            th = th0 + j * dth
            x = r * math.cos(th)
            y = r * math.sin(th)
            g.add_node(x, y)

    for i in range(n_radial - 1):
        for j in range(n_arc - 1):
            a = i * n_arc + j + 1
            b = a + 1
            c = a + n_arc + 1
            d = a + n_arc
            _split_triangle_pair(g, a, b, c, d, 1)

    if elength is None:
        arc = max(dr, inner_radius * (th1 - th0) / (n_arc - 1))
        elength = max(arc, 0.5 * dr)

    outer = _wedge_outer_ring(n_radial, n_arc)

    g.set_outer_boundary(outer)
    g.set_area_boundary(1, outer)
    g.set_area_props(1, AreaProperties(elength=elength,
                                       y_elength=elength,
                                       stretch_factor=1.0,
                                       ndrop_rate=1))
    g._sync_flags()
    return g


def _wedge_outer_ring(n_radial: int, n_arc: int) -> List[int]:
    """CCW outer boundary node list for a wedge grid."""
    ring = []
    # bottom edge (theta = theta_min): row 0, j 0..n_arc-1
    ring.extend(range(1, n_arc + 1))
    # right edge: column j=n_arc-1, i 1..n_radial-1   (skip corner)
    ring.extend(range(2 * n_arc - 1, n_radial * n_arc + 1, n_arc))
    # top edge backwards
    ring.extend(range(n_radial * n_arc, (n_radial - 1) * n_arc, -1))
    # left edge backwards (skip first corner)
    ring.extend(range((n_radial - 1) * n_arc, 1, -n_arc))
    return ring


# ======================================================================
# Layered grid
# ======================================================================
def layered_grid(title: str,
                 control_points: Sequence[Sequence[float]],
                 npts: Sequence[int],
                 n_layers: int,
                 number_along_y: bool = True,
                 plan_view: bool = False) -> Grid:
    """Generate a layered cross-section grid from control points.

    Parameters
    ----------
    control_points : list of list of float
        For each control point (in order along X)::

            [x, base_elev, top1, top2, ..., topN, dx_to_next]

        i.e. the x-coordinate, the base elevation, the layer-top
        elevations (n_layers of them) and the element length to the
        next control point.  ``dx_to_next`` is optional; if omitted the
        spacing is chosen from the X range.
    npts : list of int
        ``npts[k]`` = number of nodes *across* layer k (in the vertical
        direction).  Its length must equal n_layers.
    n_layers : int
    """
    ncp = len(control_points)
    if ncp < 2:
        raise ValueError("at least 2 control points required")
    if n_layers < 1:
        raise ValueError("at least 1 layer required")
    if len(npts) != n_layers:
        raise ValueError("npts must have one entry per layer")

    g = Grid(plan_view=plan_view)
    g.title[0] = title
    g.plan_view = plan_view

    # Expand control points: they need a full set of layer tops.  The
    # input can give; -inf for a layer that pinches out.
    xs = [cp[0] for cp in control_points]
    bases = [cp[1] for cp in control_points]
    tops = []                       # tops[k][cp] = elevation of layer k top
    for k in range(n_layers):
        tops.append([cp[2 + k] for cp in control_points])

    # node row counts: for each x column, total nodes =
    # 1 (base) + sum(npts[k]) for each layer top
    # Actually nodes across a layer: npts[k] nodes across layer k
    # means npts[k] intervals; total distinct elevations at a column =
    # 1 + sum(npts[k]) - (n_layers - 1)?  Use:
    #   layer k occupies elevations from base + sum_{<k}(...) to
    #   base + sum_{<=k}(...).
    # Simplest robust approach: construct explicit y positions per
    # column.

    # For a column x, the layer k has thickness = tops[k]-tops[k-1]
    # with tops[-1]=base.
    #
    # npts[k] is the number of nodes *across* layer k (exactly like the
    # Fortran "Number of nodes across layer", gen.f90 layer_gen).  The
    # layer thickness is divided into npts[k]-1 intervals so node k
    # sits on an interval boundary, mirroring the Fortran
    #   dy=(ytop-ybot)/(nnlyr(j)-1); ycur=ybot
    #   do k=start,nnlyr(j): new_node(xcur,ycur); ycur=ycur+dy
    # Interior layers (j>1) start at ybot+dy (the shared top of the
    # previous layer has already been created), i.e. they contribute
    # only npts[j]-1 *new* nodes.
    ycols = []                       # ycols[i] = list of y per column
    for icp in range(ncp):
        ys = [bases[icp]]
        prev = bases[icp]
        for k in range(n_layers):
            t = tops[k][icp]
            if t < prev or abs(t - prev) < 1e-12:
                continue           # zero-thickness layer
            n = int(npts[k])
            if n >= 2:
                for m in range(1, n):
                    ys.append(prev + (t - prev) * m / (n - 1))
            prev = t
        ycols.append(ys)

    ny = max(len(y) for y in ycols)       # all columns same row count
    # pad columns so the mesh is rectangular in node space
    for i, ys in enumerate(ycols):
        if len(ys) < ny:
            ext = ys[-1]
            while len(ys) < ny:
                ys.append(ext)

    ncols = len(xs)
    for i in range(ncols):
        for y in ycols[i]:
            g.add_node(xs[i], y)

    # elements: pairs of triangles per 4-node cell; since columns have
    # different y values at the same row we just connect consecutive
    # columns' rows directly (a slight distortion, exactly like the
    # original which connected borehole elevations linearly).
    nrows = ny
    for i in range(ncols - 1):
        for j in range(nrows - 1):
            a = i * nrows + j + 1
            b = a + 1
            c = a + nrows + 1
            d = a + nrows
            _split_triangle_pair(g, a, b, c, d, 1)

    if len(ycols) > 1:
        elength = min(abs(xs[1] - xs[0]) if ncols > 1 else 1.0, 1.0)
        # actually compute from first control point dx
        elength = abs(xs[1] - xs[0]) if ncols > 1 else 1.0

    elength = max(elength, 1e-6)
    outer = list(range(1, nrows + 1)) \
        + list(range(nrows, ncols * nrows + 1, nrows)) \
        + list(range(ncols * nrows, (ncols - 1) * nrows, -1)) \
        + list(range((ncols - 1) * nrows, 0, -nrows))
    g.set_outer_boundary(outer)
    g.set_area_boundary(1, outer)
    g.set_area_props(1, AreaProperties(elength=elength,
                                       y_elength=elength,
                                       stretch_factor=1.0,
                                       ndrop_rate=1))
    g._sync_flags()
    return g


# ======================================================================
# Introspection helper
# ======================================================================
def describe_generator(name: str) -> str:
    """Return a one-line description of a generator (for menu tooltips)."""
    return {
        "rectangular": "Uniform rectangular grid (Generate/Rectangular)",
        "rectangular_variable": "Rectangular grid from .GLINES spacing",
        "wedge": "Radially symmetric wedge grid (Generate/Wedge)",
        "layered": "Layered cross-section from control points",
    }.get(name, name)
