"""Geometry helpers: points, polygons, intersections and angles.

These are direct Python ports of the routines found in the original
Fortran sources (pnpoly.f90, gen2.f90 int_angle / check_olap, ...).
All angles are returned in degrees.
"""
from __future__ import annotations

import math

PI = math.pi


def int_angle(x1, y1, x0, y0, x2, y2) -> float:
    """Interior angle (degrees) at vertex (x0,y0) of the polyline
    (x1,y1)-(x0,y0)-(x2,y2).

    Returns the interior angle in [0,360] following the winding of the
    polygon (see Fortran ``int_angle``).
    """
    # angle from (x0,y0)->(x1,y1), measured from +x axis, [0,360)
    def polar(xr, yr):
        if xr < 0.0:
            if abs(yr) > 0.0:
                return 180.0 + math.degrees(math.atan(yr / xr))
            return 180.0
        if xr > 0.0:
            if yr > 0.0:
                return math.degrees(math.atan(yr / xr))
            if yr < 0.0:
                return 360.0 + math.degrees(math.atan(yr / xr))
            return 0.0
        return 90.0 if yr > 0.0 else 270.0

    theta1 = polar(x1 - x0, y1 - y0)
    theta2 = polar(x2 - x0, y2 - y0)

    fxy = (x2 - x1) * (y0 - y1) - (y2 - y1) * (x0 - x1)
    phi = abs(theta1 - theta2)
    if fxy < 0.0:
        if phi > 180.0:
            phi = 360.0 - phi
    else:
        if phi < 180.0:
            phi = 360.0 - phi
    return phi


def point_in_polygon(px, py, poly_x, poly_y) -> bool:
    """Crossing-number point-in-polygon test (Franklin 2000).

    ``poly_x``/``poly_y`` are the vertex lists (a closed polygon,
    last point may repeat the first).
    """
    cn = 0
    n = len(poly_x)
    for i in range(n - 1):
        xi, yi = poly_x[i], poly_y[i]
        xj, yj = poly_x[i + 1], poly_y[i + 1]
        if ((yi <= py) and (yj > py)) or ((yi > py) and (yj <= py)):
            vt = (py - yi) / (yj - yi)
            if px < xi + vt * (xj - xi):
                cn += 1
    return cn % 2 == 1


def segments_intersect(ax1, ay1, ax2, ay2, bx1, by1, bx2, by2,
                       olap=0.0) -> bool:
    """True if segment AB intersects segment CD (extended by ``olap``
    on the A-B end).  Port of Fortran ``check_olap``."""
    del_ = (ax2 - ax1) * (by1 - by2) - (ay2 - ay1) * (bx1 - bx2)
    if abs(del_) > 0.0:
        rmu = ((by1 - by2) * (bx1 - ax1) - (bx1 - bx2) * (by1 - ay1)) / del_
        if 0.0 <= rmu <= 1.0 + olap:
            xin = rmu * ax2 + (1.0 - rmu) * ax1
            yin = rmu * ay2 + (1.0 - rmu) * ay1
            if abs(bx1 - bx2) > 0.0:
                rmu2 = (xin - bx2) / (bx1 - bx2)
            else:
                rmu2 = (yin - by2) / (by1 - by2)
            if 0.0 <= rmu2 <= 1.0:
                return True
    return False


def intersect_polyline(polyx, polyy, px1, py1, px2, py2) -> bool:
    """True if segment (px1,py1)-(px2,py2) intersects any edge of the
    polyline.

    Direct port of ``intersect_polyline`` (pnpoly.f90), used by
    ``straight_line`` in el.f90 to test whether a trial element edge is
    cut by a boundary polyline.  The routine computes the two-parameter
    intersection (``del`` / ``del2``); both parameters must lie in
    [0,1] for an intersection.  ``polyx``/``polyy`` are the polyline
    vertex lists (``npoly`` entries, so ``npoly-1`` edges are tested).
    """
    for i in range(len(polyx) - 1):
        del_ = (polyx[i] - polyx[i + 1]) * (py2 - py1) - \
            (polyy[i] - polyy[i + 1]) * (px2 - px1)
        del2 = (px1 - px2) * (polyy[i + 1] - polyy[i]) - \
            (py1 - py2) * (polyx[i + 1] - polyx[i])
        if abs(del_) > 0.0 and abs(del2) > 0.0:
            rseg = 1.0 - ((py2 - py1) * (px2 - polyx[i + 1]) -
                          (px2 - px1) * (py2 - polyy[i + 1])) / del_
            rcut = 1.0 - ((polyy[i + 1] - polyy[i]) *
                          (polyx[i + 1] - px2) -
                          (polyx[i + 1] - polyx[i]) *
                          (polyy[i + 1] - py2)) / del2
            if 0.0 <= rseg <= 1.0 and 0.0 <= rcut <= 1.0:
                return True
    return False


def segment_length(x1, y1, x2, y2) -> float:
    return math.hypot(x2 - x1, y2 - y1)


def polygon_area(poly_x, poly_y) -> float:
    """Signed area (shoelace). Positive = CCW."""
    n = len(poly_x)
    a = 0.0
    for i in range(n - 1):
        a += poly_x[i] * poly_y[i + 1] - poly_x[i + 1] * poly_y[i]
    return a / 2.0


def polygon_is_clockwise(poly_x, poly_y) -> bool:
    return polygon_area(poly_x, poly_y) < 0.0
