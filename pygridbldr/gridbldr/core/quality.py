"""Element-quality metrics for triangular meshes.

Pure-NumPy helpers (the mesh generation code itself stays stdlib-only;
these use NumPy when present and fall back to Python loops otherwise):

- :func:`element_areas`       signed / absolute areas
- :func:`aspect_ratios`       longest edge / inradius-related metric
- :func:`min_angles`          smallest interior angle (degrees)
- :func:`max_angles`          largest interior angle (degrees)
- :func:`skewness`            normalised shape metric in [0, 1]
                              (1 = equilateral)
- :func:`delaunay_quality`    fraction of edges satisfying the empty
                              circumcircle (Delaunay) criterion
- :func:`quality_stats`       one-call summary

Quality is computed from the element connectivity alone (fast, vector
operations via NumPy when available).
"""
from __future__ import annotations

import math
from typing import Dict, List, Optional, Sequence, Tuple

from .grid import Grid


def _arrays(grid: Grid):
    try:
        import numpy as _np
    except ImportError:
        return None, None
    if not grid.in_:
        return _np, None
    elems = _np.array(grid.in_) - 1          # 0-based
    x = _np.array(grid.x, dtype=float)
    y = _np.array(grid.y, dtype=float)
    return _np, (elems, x, y)


# ======================================================================
# geometry helpers (NumPy-vectorised, fall back to pure Python)
# ======================================================================
def element_areas(grid: Grid, signed: bool = False) -> List[float]:
    """Return every element's area.

    ``signed``: the shoelace signed area (positive for CCW).
    """
    np, data = _arrays(grid)
    if data is None:
        return []
    elems, x, y = data
    if np is not None:
        xa, ya = x[elems[:, 0]], y[elems[:, 0]]
        xb, yb = x[elems[:, 1]], y[elems[:, 1]]
        xc, yc = x[elems[:, 2]], y[elems[:, 2]]
        a = (xb - xa) * (yc - ya) - (xc - xa) * (yb - ya)
        a = a * 0.5
        if not signed:
            a = np.abs(a)
        return a.tolist()
    out = []
    for e in grid.in_:
        a, b, c = e
        x1, y1 = grid.x[a - 1], grid.y[a - 1]
        x2, y2 = grid.x[b - 1], grid.y[b - 1]
        x3, y3 = grid.x[c - 1], grid.y[c - 1]
        v = 0.5 * ((x2 - x1) * (y3 - y1) - (x3 - x1) * (y2 - y1))
        out.append(v if signed else abs(v))
    return out


def aspect_ratios(grid: Grid) -> List[float]:
    """Longest-edge to smallest-height aspect ratio (>= 1).

    Recognises stretched (sliver) triangles: an equilateral triangle has
    aspect ratio 1, thin triangles have large ratios.
    """
    np, data = _arrays(grid)
    if data is None:
        return []
    elems, x, y = data
    if np is not None:
        pts = np.stack([x[elems], y[elems]], axis=2)   # (ne,3,2)
        # edges (opposite vertex i)
        e0 = pts[:, 2] - pts[:, 1]
        e1 = pts[:, 0] - pts[:, 2]
        e2 = pts[:, 1] - pts[:, 0]
        lengths = np.stack([np.linalg.norm(e0, axis=1),
                            np.linalg.norm(e1, axis=1),
                            np.linalg.norm(e2, axis=1)], axis=1)
        # heights to the 3 sides
        area2 = np.abs(
            (pts[:, 1, 0] - pts[:, 0, 0]) * (pts[:, 2, 1] - pts[:, 0, 1])
            - (pts[:, 2, 0] - pts[:, 0, 0]) * (pts[:, 1, 1] - pts[:, 0, 1]))
        heights = area2[:, None] / np.maximum(lengths, 1e-30)
        ratio = np.max(lengths, axis=1) / np.maximum(heights.min(axis=1),
                                                     1e-30)
        return ratio.tolist()
    out = []
    for e in grid.in_:
        a, b, c = e
        x1, y1 = grid.x[a - 1], grid.y[a - 1]
        x2, y2 = grid.x[b - 1], grid.y[b - 1]
        x3, y3 = grid.x[c - 1], grid.y[c - 1]
        l = [math.hypot(x1 - x2, y1 - y2),
             math.hypot(x2 - x3, y2 - y3),
             math.hypot(x3 - x1, y3 - y1)]
        area2 = abs((x2 - x1) * (y3 - y1) - (x3 - x1) * (y2 - y1))
        hmin = area2 / max(max(l), 1e-30)
        out.append(max(l) / max(hmin, 1e-30))
    return out


def _angles_np(np, elems, x, y, min_: bool):
    pts = np.stack([x[elems], y[elems]], axis=2)     # (ne,3,2)
    v = [pts[:, (i + 1) % 3] - pts[:, i] for i in range(3)]
    w = [pts[:, (i - 1) % 3] - pts[:, i] for i in range(3)]
    cosv = []
    for i in range(3):
        d = np.linalg.norm(v[i], axis=1) * np.linalg.norm(w[i], axis=1)
        cosv.append(np.clip(np.sum(v[i] * w[i], axis=1) / np.maximum(d,
                                                                      1e-30),
                            -1.0, 1.0))
    ang = np.degrees(np.arccos(np.stack(cosv, axis=1)))
    return ang.min(axis=1).tolist() if min_ else ang.max(axis=1).tolist()


def min_angles(grid: Grid) -> List[float]:
    """Smallest interior angle (degrees) per element."""
    np, data = _arrays(grid)
    if data is None:
        return []
    if np is not None:
        elems, x, y = data
        return _angles_np(np, elems, x, y, True)
    out = []
    for e in grid.in_:
        a, b, c = e
        x1, y1 = grid.x[a - 1], grid.y[a - 1]
        x2, y2 = grid.x[b - 1], grid.y[b - 1]
        x3, y3 = grid.x[c - 1], grid.y[c - 1]
        angs = []
        for (px, py), (qx, qy), (rx, ry) in (
                ((x1, y1), (x2, y2), (x3, y3)),
                ((x2, y2), (x3, y3), (x1, y1)),
                ((x3, y3), (x1, y1), (x2, y2))):
            vx, vy = qx - px, qy - py
            wx, wy = rx - px, ry - py
            d = math.hypot(vx, vy) * math.hypot(wx, wy)
            c = (vx * wx + vy * wy) / max(d, 1e-30)
            angs.append(math.degrees(math.acos(max(-1.0, min(1.0, c)))))
        out.append(min(angs))
    return out


def max_angles(grid: Grid) -> List[float]:
    """Largest interior angle (degrees) per element."""
    np, data = _arrays(grid)
    if data is None:
        return []
    if np is not None:
        elems, x, y = data
        return _angles_np(np, elems, x, y, False)
    out = []
    for e in grid.in_:
        a, b, c = e
        x1, y1 = grid.x[a - 1], grid.y[a - 1]
        x2, y2 = grid.x[b - 1], grid.y[b - 1]
        x3, y3 = grid.x[c - 1], grid.y[c - 1]
        angs = []
        for (px, py), (qx, qy), (rx, ry) in (
                ((x1, y1), (x2, y2), (x3, y3)),
                ((x2, y2), (x3, y3), (x1, y1)),
                ((x3, y3), (x1, y1), (x2, y2))):
            vx, vy = qx - px, qy - py
            wx, wy = rx - px, ry - py
            d = math.hypot(vx, vy) * math.hypot(wx, wy)
            c = (vx * wx + vy * wy) / max(d, 1e-30)
            angs.append(math.degrees(math.acos(max(-1.0, min(1.0, c)))))
        out.append(max(angs))
    return out


def skewness(grid: Grid) -> List[float]:
    """Normalised equilateral-shape metric in [0, 1] (1 = equilateral).

    ``s = 4*sqrt(3)*A / (l1^2 + l2^2 + l3^2)`` — the ratio of the actual
    triangle area to the area of an equilateral triangle with the same
    edge-length sum.
    """
    np, data = _arrays(grid)
    if data is None:
        return []
    elems, x, y = data
    if np is not None:
        pts = np.stack([x[elems], y[elems]], axis=2)
        e0 = pts[:, 2] - pts[:, 1]
        e1 = pts[:, 0] - pts[:, 2]
        e2 = pts[:, 1] - pts[:, 0]
        l = np.stack([np.linalg.norm(e0, axis=1),
                      np.linalg.norm(e1, axis=1),
                      np.linalg.norm(e2, axis=1)], axis=1)
        area2 = np.abs(
            (pts[:, 1, 0] - pts[:, 0, 0]) * (pts[:, 2, 1] - pts[:, 0, 1])
            - (pts[:, 2, 0] - pts[:, 0, 0]) * (pts[:, 1, 1] - pts[:, 0, 1]))
        s = 4.0 * math.sqrt(3.0) * (area2 * 0.5) / np.maximum(
            np.sum(l ** 2, axis=1), 1e-30)
        return np.clip(s, 0.0, 1.0).tolist()
    areas = element_areas(grid)
    out = []
    for e, ar in zip(grid.in_, areas):
        a, b, c = e
        l1 = math.hypot(grid.x[a - 1] - grid.x[b - 1],
                        grid.y[a - 1] - grid.y[b - 1])
        l2 = math.hypot(grid.x[b - 1] - grid.x[c - 1],
                        grid.y[b - 1] - grid.y[c - 1])
        l3 = math.hypot(grid.x[c - 1] - grid.x[a - 1],
                        grid.y[c - 1] - grid.y[a - 1])
        s = 4.0 * math.sqrt(3.0) * ar / max(l1 * l1 + l2 * l2 + l3 * l3,
                                            1e-30)
        out.append(max(0.0, min(1.0, s)))
    return out


def delaunay_quality(grid: Grid) -> float:
    """Fraction (0..1) of interior edges satisfying Delaunay.

    An edge is Delaunay-clean when the circumcircle of the triangle on
    one side does not contain the opposite vertex of the triangle on the
    other side (within a small tolerance).
    """
    np, data = _arrays(grid)
    if data is None or grid.ne == 0:
        return 1.0
    elems, x, y = data
    good = 0
    total = 0
    if np is not None:
        pts = np.stack([x[elems], y[elems]], axis=2)
        # build edges -> element pairs
        edge_el: Dict[Tuple[int, int], List[int]] = {}
        for k in range(grid.ne):
            for u, v in ((grid.in_[k][0], grid.in_[k][1]),
                         (grid.in_[k][1], grid.in_[k][2]),
                         (grid.in_[k][2], grid.in_[k][0])):
                key = (min(u, v), max(u, v))
                edge_el.setdefault(key, []).append(k)
        for (u, v), els in edge_el.items():
            if len(els) < 2:
                continue
            total += 1
            e1, e2 = els[0], els[1]
            # find the vertex opposite the edge in each triangle
            def _opposite(eidx, u, v):
                t = grid.in_[eidx]
                for w in t:
                    if w != u and w != v:
                        return w
                return None
            w1 = _opposite(e1, u, v)
            w2 = _opposite(e2, u, v)
            if w1 is None or w2 is None:
                continue
            # circumcircle test: power of w2 wrt circle through
            # (u,v,w1)
            xa, ya = grid.x[u - 1], grid.y[u - 1]
            xb, yb = grid.x[v - 1], grid.y[v - 1]
            xc, yc = grid.x[w1 - 1], grid.y[w1 - 1]
            xd, yd = grid.x[w2 - 1], grid.y[w2 - 1]
            d = 2 * (xa * (yb - yc) + xb * (yc - ya) + xc * (ya - yb))
            if abs(d) < 1e-30:
                continue
            ux = ((xa * xa + ya * ya) * (yb - yc)
                  + (xb * xb + yb * yb) * (yc - ya)
                  + (xc * xc + yc * yc) * (ya - yb)) / d
            uy = ((xa * xa + ya * ya) * (xc - xb)
                  + (xb * xb + yb * yb) * (xa - xc)
                  + (xc * xc + yc * yc) * (xb - xa)) / d
            r2 = (xa - ux) ** 2 + (ya - uy) ** 2
            p2 = (xd - ux) ** 2 + (yd - uy) ** 2
            tol = 1.0e-10 * max(r2, 1.0)
            if p2 <= r2 + tol:
                good += 1
        return good / total if total else 1.0
    # pure-Python fallback
    return _delaunay_py(grid)


def _delaunay_py(grid: Grid) -> float:
    edge_el: Dict[Tuple[int, int], List[int]] = {}
    for k, (a, b, c) in enumerate(grid.in_, start=1):
        for u, v in ((a, b), (b, c), (c, a)):
            key = (min(u, v), max(u, v))
            edge_el.setdefault(key, []).append(k)
    good = 0
    total = 0
    for (u, v), els in edge_el.items():
        if len(els) < 2:
            continue
        total += 1
        e1, e2 = els[0], els[1]
        def _opposite(eidx):
            t = grid.in_[eidx - 1]
            for w in t:
                if w != u and w != v:
                    return w
        w1 = _opposite(e1)
        w2 = _opposite(e2)
        if w1 is None or w2 is None:
            continue
        xa, ya = grid.x[u - 1], grid.y[u - 1]
        xb, yb = grid.x[v - 1], grid.y[v - 1]
        xc, yc = grid.x[w1 - 1], grid.y[w1 - 1]
        xd, yd = grid.x[w2 - 1], grid.y[w2 - 1]
        d = 2 * (xa * (yb - yc) + xb * (yc - ya) + xc * (ya - yb))
        if abs(d) < 1e-30:
            continue
        ux = ((xa * xa + ya * ya) * (yb - yc)
              + (xb * xb + yb * yb) * (yc - ya)
              + (xc * xc + yc * yc) * (ya - yb)) / d
        uy = ((xa * xa + ya * ya) * (xc - xb)
              + (xb * xb + yb * yb) * (xa - xc)
              + (xc * xc + yc * yc) * (xb - xa)) / d
        r2 = (xa - ux) ** 2 + (ya - uy) ** 2
        p2 = (xd - ux) ** 2 + (yd - uy) ** 2
        if p2 <= r2 + 1e-10 * max(r2, 1.0):
            good += 1
    return good / total if total else 1.0


def quality_stats(grid: Grid) -> Dict[str, float]:
    """One-call summary of mesh quality.

    Returns ``{"ne", "min_area", "max_area", "mean_area", "min_angle",
    "max_angle", "min_skew", "mean_skew", "aspect_ratio_95",
    "delaunay"}``.
    """
    if not grid.ne:
        return {"ne": 0}
    areas = element_areas(grid)
    mins = min_angles(grid)
    maxs = max_angles(grid)
    skews = skewness(grid)
    asp = sorted(aspect_ratios(grid))
    p95 = asp[int(len(asp) * 0.95)] if asp else 0.0
    return {
        "ne": grid.ne,
        "min_area": min(areas) if areas else 0.0,
        "max_area": max(areas) if areas else 0.0,
        "mean_area": sum(areas) / len(areas) if areas else 0.0,
        "min_angle": min(mins) if mins else 0.0,
        "max_angle": max(maxs) if maxs else 0.0,
        "min_skew": min(skews) if skews else 0.0,
        "mean_skew": sum(skews) / len(skews) if skews else 0.0,
        "aspect_ratio_95": p95,
        "delaunay": delaunay_quality(grid),
    }
