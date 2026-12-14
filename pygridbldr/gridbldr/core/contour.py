"""Contours and colour fills for nodal / element property values.

Ports of the plotting-independent parts of the Fortran GRID BUILDER:

- ``contours_to_overlay``  (ovr.f90)  -- write contour lines of a nodal
  function as a ``.ovr`` overlay file
- contour-line segment computation (the per-value geometry of
  ``plt.f90``'s ``plot_cline``)
- discrete colour-fill classification (``col.f90`` ``set_fill_params`` /
  ``sort_by_freq``)

The original program draws everything on a graphics device; here we
keep the geometry + bookkeeping so a GUI or exporter can render it and
so tests can be run headless.
"""
from __future__ import annotations

import math
from typing import Dict, List, Optional, Sequence, Tuple

from .grid import Grid


# ======================================================================
# contour lines
# ======================================================================
def contour_segments(grid: Grid, values: Sequence[float],
                     cmin: float, cmax: float, cint: float,
                     ncol: int = 16) -> List[List[Tuple[float, float]]]:
    """Compute contour-line segments of a node-based function.

    ``values`` is the per-node value list (length ``grid.nn``).

    Returns the contour lines as a list of point-lists; each contour
    level contributes the polyline segments found by marching through
    the triangular elements (the same construction the Fortran
    ``contours_to_overlay`` routine writes to a ``.ovr`` file).
    """
    if cint <= 0.0 or grid.ne == 0:
        return []
    ne = grid.ne
    out: List[List[Tuple[float, float]]] = []

    cntr = cmin
    while cntr <= cmax:
        for i in range(1, ne + 1):
            a, b, c = grid.in_[i - 1]
            p1 = values[a - 1]
            p2 = values[b - 1]
            p3 = values[c - 1]
            emin = min(p1, p2, p3)
            emax = max(p1, p2, p3)
            if not (emin <= cntr <= emax):
                continue
            # skip degenerate cases
            if abs(p3 - p1) < 1e-20 and abs(p2 - p1) < 1e-20:
                continue

            pnt: List[Tuple[float, float]] = []

            def interp(v1, x1, y1, v2, x2, y2, tol=1.0e-20):
                if abs(v1 - v2) > tol:
                    rmu = (cntr - v2) / (v1 - v2)
                    if 0.0 <= rmu <= 1.0:
                        return (rmu * x1 + (1.0 - rmu) * x2,
                                rmu * y1 + (1.0 - rmu) * y2)
                    return None
                if abs(v1 - cntr) < 1e-20:
                    return ((x1 + x2) / 2.0, (y1 + y2) / 2.0)
                return None

            p = interp(p1, grid.x[a - 1], grid.y[a - 1],
                       p2, grid.x[b - 1], grid.y[b - 1])
            if p is not None:
                pnt.append(p)
            if len(pnt) >= 2:
                pass
            if len(pnt) < 2:
                p = interp(p2, grid.x[b - 1], grid.y[b - 1],
                           p3, grid.x[c - 1], grid.y[c - 1])
                if p is not None:
                    pnt.append(p)
            if len(pnt) < 2:
                p = interp(p3, grid.x[c - 1], grid.y[c - 1],
                           p1, grid.x[a - 1], grid.y[a - 1])
                if p is not None:
                    pnt.append(p)

            if len(pnt) >= 2:
                out.append(pnt[:2])
        cntr += cint
    return out


def contours_to_overlay(grid: Grid, values: Sequence[float],
                        cmin: float, cmax: float, cint: float,
                        ncol: int = 16,
                        name: str = "contours",
                        path: Optional[str] = None) -> str:
    """Write the contour lines of ``values`` as a ``.ovr`` overlay file.

    Mirrors ``contours_to_overlay`` (ovr.f90): for every contour value
    between ``cmin`` and ``cmax`` (step ``cint``) every element that
    contains the value contributes a 2-point polyline segment to the
    overlay.

    Returns the path written (``cur_nprp_name + '.ovr'`` by default).
    """
    if path is None:
        path = name + ".ovr"
    segs = contour_segments(grid, values, cmin, cmax, cint, ncol)
    with open(path, "w") as f:
        f.write(f" {name} contours from GB\n")
        f.write(" .true.\n")
        f.write(" -999.   -999.\n")
        for (x1, y1), (x2, y2) in segs:
            f.write(f" {x1:.15g} {y1:.15g}\n")
            f.write(f" {x2:.15g} {y2:.15g}\n")
            f.write(" -999. -999.\n")
    return path


# ======================================================================
# discrete colour fills
# ======================================================================
def discrete_fill_params(values: Sequence[float],
                         ncf_req: Optional[int] = None,
                         isort: int = 0):
    """Compute the discrete-value colour-fill configuration.

    Port of ``set_fill_params`` + ``sort_by_freq`` / ``sort_by_size``
    (col.f90): the range of the values is divided into a set of
    contiguous classes and the classes are sorted so that the most
    frequent (or largest/smallest, depending on ``isort``) fill values
    come first.

    Returns ``(classes, indices)`` where ``classes`` is a list of
    ``(vmin, vmax)`` pairs (contiguous intervals, i.e. class boundaries)
    and ``indices`` the corresponding per-node class number (0-based).

    ``isort``: 0 = by frequency, 1 = by size ascending,
    2 = by size descending.
    """
    if not values:
        return [], []
    n = len(values)
    vmin = min(values)
    vmax = max(values)
    if vmax == vmin:
        return [(vmin, vmax)], [0] * n

    ncf = int(ncf_req) if ncf_req else 16
    span = (vmax - vmin)
    # build initial contiguous classes
    bounds: List[Tuple[float, float]] = []
    for k in range(ncf):
        lo = vmin + span * k / ncf
        hi = vmin + span * (k + 1) / ncf
        bounds.append((lo, hi))

    # per-node class (last class includes vmax)
    idx = [0] * n
    for i, v in enumerate(values):
        c = int((v - vmin) / span * ncf)
        if c >= ncf:
            c = ncf - 1
        idx[i] = c

    # sort classes
    order = list(range(ncf))
    if isort == 1:
        order.sort(key=lambda k: bounds[k][1] - bounds[k][0])
    elif isort == 2:
        order.sort(key=lambda k: -(bounds[k][1] - bounds[k][0]))
    else:
        freq = [0] * ncf
        for c in idx:
            freq[c] += 1
        order.sort(key=lambda k: -freq[k])

    sorted_bounds = [bounds[k] for k in order]
    # remap indices through the order permutation
    remap = [0] * ncf
    for new_pos, old in enumerate(order):
        remap[old] = new_pos
    new_idx = [remap[c] for c in idx]
    return sorted_bounds, new_idx


def fill_class_counts(values: Sequence[float],
                      ncf_req: Optional[int] = None
                      ) -> List[Tuple[float, float, int]]:
    """Return ``(vmin, vmax, count)`` for each discrete fill class,
    sorted by frequency of occurrence (descending)."""
    bounds, idx = discrete_fill_params(values, ncf_req, isort=0)
    counts = [0] * len(bounds)
    for c in idx:
        counts[c] += 1
    return [(b[0], b[1], counts[k]) for k, b in enumerate(bounds)]


# ======================================================================
# helpers
# ======================================================================
def default_contour_params(values: Sequence[float],
                           ncol: int = 16) -> Tuple[float, float, float]:
    """Generate a sensible (cmin, cmax, cint) for ``values``.

    Matches the Fortran ``set_cont_params``: the range is rounded up to
    ``ncol`` nice intervals.
    """
    if not values:
        return 0.0, 1.0, 1.0
    vmin = min(values)
    vmax = max(values)
    if vmax <= vmin:
        return vmin, vmin + 1.0, 1.0
    span = vmax - vmin
    # snap to a "nice" increment: 1,2,5 * 10^k
    raw = span / max(ncol, 1)
    if raw <= 0:
        return vmin, vmax, 1.0
    mag = 10.0 ** math.floor(math.log10(raw))
    norm = raw / mag
    if norm <= 1:
        step = mag
    elif norm <= 2:
        step = 2 * mag
    elif norm <= 5:
        step = 5 * mag
    else:
        step = 10 * mag
    cmin = math.floor(vmin / step) * step
    cmax = math.ceil(vmax / step) * step
    if cmax <= cmin:
        cmax = cmin + step
    return cmin, cmax, step
