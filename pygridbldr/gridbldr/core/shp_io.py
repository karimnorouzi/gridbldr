"""GIS shapefile import for pygridbldr.

Converts ESRI shapefiles (and any format Geopandas can read, e.g.
``.gpkg``, ``.geojson``, ``.json``) into the internal GRID BUILDER
data model so the existing mesh generators can be used directly.

Two kinds of feature are supported:

* **Boundary** (polygon features) -- the outer domain boundary plus any
  holes and internal "island"/sub-area boundaries.  The first polygon's
  exterior ring becomes area 1 (the outer boundary); each hole becomes
  a hole area; any additional polygon exteriors become internal area
  boundaries (multi-area/annulus meshes).

* **Stream network** (line features) -- each polyline becomes a *cut*
  line (an internal mesh refinement line partitioning the domain, see
  ``gridbldr.core.cuts``) and the ordered vertex lists are also written
  to a ``.reach`` file so the river module (``gridbldr.core.river``)
  can consume it.

Coordinate handling
-------------------
Shapefile coordinates are almost always in a geographic/projected CRS
while the mesh generators expect plain Cartesian metres.  ``to_local_xy``
reprojects to the UTM zone of the data centroid (or a user-provided
target EPSG) so a 30-second-field model still yields sensible element
lengths.  The returned grid's coordinates are in that local projection.
"""
from __future__ import annotations

import math
import os
from typing import List, Optional, Sequence, Tuple

from .grid import Grid, AreaProperties


def _pick_utm_epsg(lon: float, lat: float) -> int:
    """Choose a UTM EPSG code that covers (lon, lat)."""
    zone = int((lon + 180.0) // 6) + 1
    zone = max(1, min(zone, 60))
    if lat >= 0:
        return 32600 + zone
    return 32700 + zone


def to_local_xy(gdf, target_epsg: Optional[int] = None):
    """Reproject a GeoDataFrame to local Cartesian metres.

    If ``target_epsg`` is given it is used directly; otherwise the UTM
    zone nearest the data centroid is chosen.  Returns ``(gdf_local,
    epsg)``.  If the data is already projected (no EPSG:4326), the frame
    is returned unchanged with its own CRS.
    """
    if gdf is None or len(gdf) == 0:
        return gdf, None
    src = gdf.crs
    if src is None:
        raise ValueError("shapefile has no coordinate reference system; "
                         "reproject the data or pass target_epsg")
    if target_epsg is not None:
        out = gdf.to_crs(epsg=target_epsg)
        return out, target_epsg
    if src.is_geographic:
        # centroid in lon/lat
        cx = gdf.total_bounds[[0, 2]].mean()
        cy = gdf.total_bounds[[1, 3]].mean()
        epsg = _pick_utm_epsg(cx, cy)
        return gdf.to_crs(epsg=epsg), epsg
    # already projected -- keep as-is
    return gdf, int(src.to_epsg() or 0)


def _ring_points(ring) -> List[Tuple[float, float]]:
    """Return the ring's coordinates as a list of (x, y) tuples."""
    return [(float(x), float(y)) for x, y in ring.coords]


def _ring_area(points: Sequence[Tuple[float, float]]) -> float:
    """Signed shoelace area of a ring (positive = counter-clockwise)."""
    s = 0.0
    n = len(points)
    for i in range(n):
        x1, y1 = points[i]
        x2, y2 = points[(i + 1) % n]
        s += x1 * y2 - x2 * y1
    return 0.5 * s


def _dedup_ring(points: Sequence[Tuple[float, float]],
                tol: float = 1.0e-9
                ) -> List[Tuple[float, float]]:
    """Drop consecutive duplicate vertices (and the closing duplicate)."""
    out = []
    for p in points:
        if out and abs(p[0] - out[-1][0]) < tol and abs(p[1] - out[-1][1]) < tol:
            continue
        out.append(p)
    if len(out) > 1 and abs(out[0][0] - out[-1][0]) < tol and \
            abs(out[0][1] - out[-1][1]) < tol:
        out.pop()
    return out


def _close_ring(points: Sequence[Tuple[float, float]]
                ) -> List[Tuple[float, float]]:
    """Return the ring with the first point repeated at the end (the
    GRID BUILDER ``bn(a,0)==bn(a,nbn)`` wrap convention)."""
    pts = list(points)
    if pts and pts[0] != pts[-1]:
        pts.append(pts[0])
    return pts


def boundary_to_grid(
        gdf,
        elength: float = 100.0,
        stretch: float = 2.0,
        ndrop: int = 1,
        target_epsg: Optional[int] = None,
        title: str = "shapefile",
        progress=None) -> Tuple[Grid, Optional[int]]:
    """Build a :class:`Grid` from a polygon (boundary) GeoDataFrame.

    Parameters
    ----------
    gdf : GeoDataFrame
        Polygon (or MultiPolygon) features.  The *first* polygon's
        exterior ring is the outer boundary (area 1).  Every subsequent
        polygon exterior becomes an internal area boundary.  Interior
        rings (holes) of every polygon become hole areas.
    elength, stretch, ndrop : float / int
        Per-area mesh-generation parameters applied to every area.
    target_epsg : int, optional
        Force a target projection; by default the local UTM of the data
        centroid is chosen.
    title : str
        Grid title.

    Returns
    -------
    (grid, epsg) -- epsg is the projection applied (or 0 if already
    projected).
    """
    if gdf is None or len(gdf) == 0:
        raise ValueError("boundary shapefile is empty")
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731

    gdf_local, epsg = to_local_xy(gdf, target_epsg)

    g = Grid(plan_view=True)
    g.title[0] = title
    g.plan_view = True

    # flatten multi-polygons into individual polygon features
    polys = []
    for geom in gdf_local.geometry:
        if geom is None:
            continue
        if geom.geom_type == "Polygon":
            polys.append(geom)
        elif geom.geom_type == "MultiPolygon":
            polys.extend(list(geom.geoms))
    if not polys:
        raise ValueError("boundary shapefile contains no polygons")

    # ---- area 1 = exterior of the first polygon ----------------------
    outer_ring = polys[0].exterior
    outer_pts = _dedup_ring(_ring_points(outer_ring))
    if len(outer_pts) < 3:
        raise ValueError("outer boundary polygon has too few vertices")
    # orient the outer boundary counter-clockwise (signed area > 0)
    if _ring_area(outer_pts) < 0:
        outer_pts.reverse()
    node_ids = [g.add_node(*p) for p in outer_pts]
    g.set_outer_boundary(node_ids)
    g.set_area_boundary(1, node_ids)
    g.set_area_props(1, AreaProperties(elength=elength,
                                       y_elength=elength,
                                       stretch_factor=stretch,
                                       ndrop_rate=ndrop))

    # ---- holes + internal polygons ----------------------------------
    next_area = 2
    total_polys = len(polys)

    def add_poly_ring(points, hole: bool):
        nonlocal next_area
        pts = _dedup_ring(points)
        if len(pts) < 3:
            return
        # holes must run clockwise (signed area < 0) to be read
        # correctly by the triangulation engines
        if hole and _ring_area(pts) > 0:
            pts.reverse()
        if not hole and _ring_area(pts) < 0:
            pts.reverse()
        ids = [g.add_node(*p) for p in pts]
        g.set_area_boundary(next_area, ids)
        g.set_area_props(next_area, AreaProperties(
            elength=elength, y_elength=elength,
            stretch_factor=stretch, ndrop_rate=ndrop, hole=hole))
        next_area += 1

    done = 1
    # holes of the first polygon
    for interior in polys[0].interiors:
        add_poly_ring(_ring_points(interior), hole=True)
    done += 1
    progress(int(done / total_polys * 50),
             f"Boundary polygons {done}/{total_polys}")

    # subsequent polygons: exterior = internal area, holes = holes
    for i in range(1, len(polys)):
        poly = polys[i]
        add_poly_ring(_ring_points(poly.exterior), hole=False)
        for interior in poly.interiors:
            add_poly_ring(_ring_points(interior), hole=True)
        done += 1
        progress(int(done / total_polys * 50),
                 f"Boundary polygons {done}/{total_polys}")

    g._sync_flags()
    progress(100, f"Imported boundary: {g.nn} nodes, {g.area} areas")
    return g, epsg


def stream_to_cuts(
        gdf,
        grid: Optional[Grid] = None,
        target_epsg: Optional[int] = None):
    """Convert stream/line features to cut polylines.

    Each line feature is returned as a list of (x, y) vertex tuples in
    the local projection (reprojected to match the grid).  If ``grid``
    is given, the lines are reprojected to the same CRS as the grid
    (grid CRS passed via ``grid.crs`` attribute if set).
    """
    if gdf is None or len(gdf) == 0:
        return [], None
    gdf_local, epsg = to_local_xy(gdf, target_epsg)
    lines = []
    for geom in gdf_local.geometry:
        if geom is None:
            continue
        if geom.geom_type == "LineString":
            lines.append(_ring_points(geom))
        elif geom.geom_type == "MultiLineString":
            for part in geom.geoms:
                lines.append(_ring_points(part))
    return lines, epsg


def build_with_stream(boundary_gdf, stream_gdf, elength=100.0,
                      stretch=2.0, ndrop=1,
                      target_epsg: Optional[int] = None,
                      title: str = "shapefile", progress=None):
    """Full workflow: boundary polygon(s) + stream network.

    Returns ``(grid, epsg, cut_lines)`` where ``cut_lines`` are the
    stream polylines (in local metres) ready to be passed to
    :func:`gridbldr.core.cuts.add_cut` -- or applied immediately by
    setting ``apply_cuts=True``.
    """
    grid, epsg = boundary_to_grid(
        boundary_gdf, elength=elength, stretch=stretch, ndrop=ndrop,
        target_epsg=target_epsg, title=title, progress=progress)
    cuts, _ = stream_to_cuts(stream_gdf, grid, target_epsg=epsg)
    return grid, epsg, cuts


def apply_cuts(grid: Grid, cut_lines: Sequence[Sequence[Tuple[float, float]]],
               progress=None) -> int:
    """Apply stream polyline vertices as cut lines.

    Each polyline is interpolated onto the grid's area boundaries via
    :func:`gridbldr.core.cuts.add_cut`, subdividing the domain along
    the stream.  Returns the total number of intercepts.
    """
    from .cuts import add_cut
    total = 0
    for i, line in enumerate(cut_lines):
        if len(line) < 2:
            continue
        xs = [p[0] for p in line]
        ys = [p[1] for p in line]
        n = add_cut(grid, xs, ys, progress=progress)
        total += n
        if progress:
            progress(int((i + 1) / len(cut_lines) * 100),
                     f"Cut {i + 1}/{len(cut_lines)}: {n} intercepts")
    return total


def write_reach_file(grid: Grid, path: str, cut_lines,
                     name: str = "stream") -> None:
    """Write stream cut lines as a ``.reach.<name>`` file.

    The first cut's vertices are snapped to the nearest grid nodes so
    the river module's node-based reach format can refer to real node
    numbers.
    """
    from .river import save_reach
    rows: List[Tuple[int, float]] = []
    if cut_lines:
        line = cut_lines[0]
        px, py = [p[0] for p in line], [p[1] for p in line]
        nodes = []
        for x, y in zip(px, py):
            best, bestd = 1, 1e18
            for i in range(grid.nn):
                dx = grid.x[i] - x
                dy = grid.y[i] - y
                d = dx * dx + dy * dy
                if d < bestd:
                    bestd = d
                    best = i + 1
            nodes.append(best)
        for i in range(len(nodes) - 1):
            a, b = nodes[i], nodes[i + 1]
            d = math.hypot(grid.x[a - 1] - grid.x[b - 1],
                           grid.y[a - 1] - grid.y[b - 1])
            rows.append((a, d))
    save_reach(path, name, rows)
