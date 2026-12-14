"""Kriging interpolation (GRID BUILDER Chapter 6.6).

Implements "universal kriging" in the simple form used by the original
program:

- best-fit semivariogram model (linear, spherical, exponential,
  gaussian, x-corr) fitted to the field data via least squares over the
  empirical semivariances in bins;
- ordinary / universal kriging interpolation at arbitrary points with a
  drift term (the original offered 1st, 2nd and 3rd order drift);
- estimation of the kriging standard error (square root of the kriging
  variance).

The actual kriging solve and the variogram least-squares fit are
delegated to the well-tested ``pykrige`` package.  pykrige implements
exactly the same linear Lagrange-multiplier kriging system::

    [ G   F ] [ w ]   [ g ]
    [ F^T 0 ] [ m ] = [ f ]

where G(i,j) = gamma(lag point_i - point_j), g(i) = gamma(lag
point_i - target), and F is the drift matrix (1 for ordinary kriging,
or the polynomial basis for universal kriging).

Model mapping
-------------
pykrige names most of the GRID BUILDER models identically.  GRID
BUILDER's exponential model uses ``1 - exp(-h/a)`` (a effective range);
pykrige's uses the standard ``1 - exp(-3 h/a)`` convention, so the
fitted exponent parameter is scaled by 3.  The ``x_corr`` anisotropic
model has no pykrige equivalent and is mapped onto pykrige's
``gaussian`` model with anisotropy (``anisotropy_scaling`` /
``anisotropy_angle`` derived from ``lambda1`` / ``lambda2``).
"""
from __future__ import annotations

import math
from typing import Dict, List, Optional, Sequence, Tuple

import numpy as np

from .fielddata import FieldData, Semivariogram

# pykrige brings its own scipy dependency; raise a helpful error if the
# optional dependency is missing so the rest of the package still works.
try:
    from pykrige.ok import OrdinaryKriging
    from pykrige.uk import UniversalKriging
except ImportError:  # pragma: no cover - exercised without pykrige
    OrdinaryKriging = None
    UniversalKriging = None


# ======================================================================
# empirical semivariance
# ======================================================================
def empirical_semivariogram(fd: FieldData, nbins: int = 20):
    """Compute lag-distance bins and empirical semivariances.

    Returns (h, gamma) two lists of the bin mid-distance and the
    average semivariance of all pairs whose lag falls in the bin.
    """
    n = fd.npoints
    if n < 2:
        return [], []
    pairs = []
    max_d = 0.0
    for i in range(n):
        xi, yi, zi = fd.x[i], fd.y[i], fd.values[i]
        for j in range(i + 1, n):
            dx = xi - fd.x[j]
            dy = yi - fd.y[j]
            h = math.hypot(dx, dy)
            if h <= 0:
                continue
            g = 0.5 * (zi - fd.values[j]) ** 2
            pairs.append((h, g))
            max_d = max(max_d, h)
    if not pairs:
        return [], []
    pairs.sort()
    step = max_d / nbins if nbins > 0 else max_d
    hbins: Dict[int, List[float]] = {}
    for h, g in pairs:
        idx = min(nbins - 1, int(h / step)) if step > 0 else 0
        hbins.setdefault(idx, []).append((h, g))
    hs = []
    gs = []
    for idx in sorted(hbins):
        data = hbins[idx]
        hs.append(sum(h for h, _ in data) / len(data))
        gs.append(sum(g for _, g in data) / len(data))
    return hs, gs


# ----------------------------------------------------------------------
# variogram fitting via pykrige's least-squares fit
# ----------------------------------------------------------------------
def _pykrige_model_name(model: str) -> str:
    """Map a GRID BUILDER model name onto a pykrige variogram model."""
    if model == "x_corr":
        return "gaussian"
    return model


def _sample_variance(fd: FieldData) -> float:
    vals = fd.values
    if not vals:
        return 1.0
    mean = sum(vals) / len(vals)
    return sum((v - mean) ** 2 for v in vals) / max(1, len(vals))


def _params_to_semivariogram(fd: FieldData, model: str,
                             params) -> Semivariogram:
    """Convert pykrige's ``variogram_model_parameters`` into a
    :class:`Semivariogram` so the public object keeps the GRID BUILDER
    semantics (``sigma2`` = variance/sill, ``range``/``slope`` =
    GRID BUILDER parameters).

    pykrige parameter layouts (``[range, psill, nugget]`` for the
    bounded models, ``[slope, nugget]`` for linear).
    """
    vg = Semivariogram(model=model)
    vg.sigma2 = max(_sample_variance(fd), 1e-12)
    try:
        if model == "linear":
            slope = float(params[0])          # pykrige: slope, nugget
            vg.slope = max(slope, 1e-12)
            # the range where a linear gamma reaches the sill
            vg.range = (vg.sigma2 / vg.slope) if vg.slope > 0 else 1.0
        elif model == "spherical":
            r = float(params[0])
            sill = float(params[1])
            vg.range = max(r, 1e-12)          # pykrige: full range
            if sill > 0:
                vg.sigma2 = sill
        else:                                 # exponential & gaussian
            r = float(params[0])
            sill = float(params[1])
            # pykrige exponential range is the 1/e distance scaled to
            # the classic a/3 (range/3).  GRID BUILDER uses a directly.
            if model == "exponential":
                vg.range = max(r / 3.0, 1e-12)
            else:
                vg.range = max(r, 1e-12)
            if sill > 0:
                vg.sigma2 = sill
    except (TypeError, ValueError, IndexError):
        pass
    # x_corr anisotropy lengths: from the coordinate extents
    if model == "x_corr":
        try:
            vg.lambda1 = max(abs(fd.x[i] - fd.x[j])
                             for i in range(len(fd.x))
                             for j in range(i + 1, len(fd.x))) or 1.0
            vg.lambda2 = max(abs(fd.y[i] - fd.y[j])
                             for i in range(len(fd.y))
                             for j in range(i + 1, len(fd.y))) or 1.0
        except ValueError:
            vg.lambda1 = vg.range
            vg.lambda2 = vg.range
    return vg


def fit_semivariogram(fd: FieldData,
                      model: Optional[str] = None,
                      nbins: int = 20) -> Semivariogram:
    """Fit the requested (or the current) variogram model to the field
    data.

    The fit is delegated to pykrige's ``OrdinaryKriging`` least-squares
    fit of the empirical variogram (``pykrige.variogram_model``).
    """
    model = model or fd.variogram.model
    vg = Semivariogram(model=model)
    vg.sigma2 = max(_sample_variance(fd), 1e-12)

    if fd.npoints < 2 or OrdinaryKriging is None:
        return vg

    xs = np.asarray(fd.x, dtype=float)
    ys = np.asarray(fd.y, dtype=float)
    zs = np.asarray(fd.values, dtype=float)
    try:
        ok = OrdinaryKriging(xs, ys, zs,
                             variogram_model=_pykrige_model_name(model),
                             nlags=nbins, verbose=False)
        params = ok.variogram_model_parameters
        return _params_to_semivariogram(fd, model, params)
    except Exception:
        # degenerate data (too few / constant) -> defaults, exactly as
        # the original falls back to the sample variance
        return vg


# ======================================================================
# ordinary / universal kriging (via pykrige)
# ======================================================================
def _nearest_indices(fd: FieldData, x: float, y: float,
                     npoints: Optional[int]) -> List[int]:
    """Indices of the ``npoints`` nearest field points to (x, y)."""
    pts = list(range(fd.npoints))
    if npoints is not None and npoints < len(pts):
        ds = sorted((math.hypot(fd.x[i] - x, fd.y[i] - y), i)
                    for i in pts)
        pts = [i for _, i in ds[:npoints]]
    return pts


def _uk_drift_terms(order: int):
    """pykrige ``drift_terms`` + functional basis for a polynomial
    drift of the given order (0 = plain OK).

    Returns (pykrige_terms, functional_basis) where
    ``functional_basis`` is a list of callables
    ``f(x, y) -> x^a y^b`` for the terms beyond pykrige's built-in
    linear/quadratic support.
    """
    if order == 1:
        return ["regional_linear"], []
    if order == 2:
        return ["regional_quadratic"], []
    if order >= 3:
        funcs = [
            lambda x, y: x ** 3,
            lambda x, y: x ** 2 * y,
            lambda x, y: x * y ** 2,
            lambda x, y: y ** 3,
        ]
        if order == 3:
            return ["regional_linear", "functional"], funcs
        # 4th order and above: add the remaining monomials
        funcs = funcs + [
            lambda x, y: x ** 4,
            lambda x, y: x ** 3 * y,
            lambda x, y: x ** 2 * y ** 2,
            lambda x, y: x * y ** 3,
            lambda x, y: y ** 4,
        ]
        return ["regional_linear", "functional"], funcs
    return [], []


def _drift_value(fd: FieldData, pts: Sequence[int], x: float, y: float,
                 order: int) -> Optional[float]:
    """Value of the best-fit polynomial drift surface at (x, y),
    estimated by least squares on the selected field points (the drift
    component of universal kriging)."""
    if order <= 0 or len(pts) < 3:
        return None
    terms = []
    if order >= 1:
        terms.append((1, 0))
        terms.append((0, 1))
    if order >= 2:
        terms.append((2, 0))
        terms.append((1, 1))
        terms.append((0, 2))
    if order >= 3:
        terms.append((3, 0))
        terms.append((2, 1))
        terms.append((1, 2))
        terms.append((0, 3))

    z = np.array([fd.values[i] for i in pts], dtype=float)
    # constant offset is removed by the kriging system; fit the
    # polynomial about the mean sample location for conditioning
    mx = sum(fd.x[i] for i in pts) / len(pts)
    my = sum(fd.y[i] for i in pts) / len(pts)
    Ac = np.array([[(xx - mx) ** a * (yy - my) ** b for (a, b) in terms]
                   for xx, yy in zip((fd.x[i] for i in pts),
                                     (fd.y[i] for i in pts))],
                  dtype=float)
    coef, *_ = np.linalg.lstsq(Ac, z, rcond=None)
    return float(sum(coef[k] * (x - mx) ** a * (y - my) ** b
                     for k, (a, b) in enumerate(terms)))


def krige_point(fd: FieldData, x: float, y: float,
                npoints: Optional[int] = None,
                variogram: Optional[Semivariogram] = None,
                drift_order: int = 0):
    """Krige a single point.

    Returns ``(estimate, stdev, drift)`` where ``stdev`` is the square
    root of the kriging variance and ``drift`` is the drift-polynomial
    value (for universal kriging) or None.

    Only the ``npoints`` nearest field points are used (GRID BUILDER
    lets the user choose; the default is all points).
    """
    if fd.npoints == 0:
        return 0.0, 0.0, None
    if OrdinaryKriging is None:
        raise ImportError("kriging requires the 'pykrige' package")
    vg = variogram or fd.variogram

    pts = _nearest_indices(fd, x, y, npoints)
    n = len(pts)
    if n < 2:
        # single (or degenerate) point -> nearest-neighbour fallback
        i = pts[0]
        return float(fd.values[i]), 0.0, None

    xs = np.array([fd.x[i] for i in pts], dtype=float)
    ys = np.array([fd.y[i] for i in pts], dtype=float)
    zs = np.array([fd.values[i] for i in pts], dtype=float)

    # map the GRID BUILDER semivariogram onto pykrige parameters
    params = _semivariogram_to_pykrige(vg)

    try:
        if drift_order <= 0:
            ok = OrdinaryKriging(
                xs, ys, zs,
                variogram_model=_pykrige_model_name(vg.model),
                variogram_parameters=params,
                anisotropy_scaling=_anisotropy_scaling(vg),
                anisotropy_angle=0.0,
                verbose=False)
            est, std = ok.execute("points", [x], [y])
            return float(est[0]), float(std[0]), None
        # universal kriging with a polynomial drift
        terms, funcs = _uk_drift_terms(drift_order)
        uk = UniversalKriging(
            xs, ys, zs,
            variogram_model=_pykrige_model_name(vg.model),
            variogram_parameters=params,
            drift_terms=terms,
            functional_drift=funcs,
            anisotropy_scaling=_anisotropy_scaling(vg),
            anisotropy_angle=0.0,
            verbose=False)
        est, std = uk.execute("points", [x], [y])
    except Exception:
        # singular / badly conditioned system -> plain inverse-distance
        # fallback (matches the original behaviour)
        w = [1.0 / max(math.hypot(fd.x[i] - x, fd.y[i] - y), 1e-30)
             for i in pts]
        sw = sum(w)
        est = sum(w[k] * fd.values[pts[k]] for k in range(n)) / sw
        return est, 0.0, None

    drift = _drift_value(fd, pts, x, y, drift_order)
    return float(est[0]), float(std[0]), drift


def _anisotropy_scaling(vg: Semivariogram) -> float:
    """pykrige ``anisotropy_scaling`` (>=1) from the x_corr lambda
    ratio; 1.0 for the isotropic models."""
    if vg.model != "x_corr":
        return 1.0
    l1 = vg.lambda1 if vg.lambda1 else 1.0
    l2 = vg.lambda2 if vg.lambda2 else 1.0
    return max(l1 / l2, l2 / l1, 1.0)


def _semivariogram_to_pykrige(vg: Semivariogram):
    """Convert a :class:`Semivariogram` into pykrige
    ``variogram_parameters``.

    pykrige layouts: linear ``[slope, nugget]``; bounded models
    ``[range, psill, nugget]`` (exponential range stored as the 1/e
    distance, i.e. pykrige's a/3 convention).
    """
    m = vg.model
    if m == "linear":
        return [max(vg.slope, 1e-12), 0.0]
    if m == "spherical":
        return [max(vg.range, 1e-12), max(vg.sigma2, 1e-12), 0.0]
    if m == "exponential":
        # pykrige's range parameter is the a/3 effective range
        return [max(vg.range * 3.0, 1e-12), max(vg.sigma2, 1e-12), 0.0]
    if m == "gaussian":
        return [max(vg.range, 1e-12), max(vg.sigma2, 1e-12), 0.0]
    # x_corr -> gaussian + anisotropy
    return [max(vg.range, 1e-12), max(vg.sigma2, 1e-12), 0.0]


# ======================================================================
# mesh convenience
# ======================================================================
def krige_nodes(grid, fd: FieldData, chosen: Optional[Sequence[int]] = None,
                npoints: Optional[int] = None,
                variogram: Optional[Semivariogram] = None,
                drift_order: int = 0, progress=None) -> None:
    """Krige a value for every (chosen) node and store in grid.nprop."""
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    nodes = chosen if chosen is not None else list(range(1, grid.nn + 1))
    total = len(nodes)
    for k, n in enumerate(nodes):
        est, _, _ = krige_point(fd, grid.x[n - 1], grid.y[n - 1],
                                npoints=npoints, variogram=variogram,
                                drift_order=drift_order)
        grid.nprop[n - 1] = est
        if k % max(1, total // 20) == 0:
            progress(int(k / max(1, total) * 100), "Kriging nodes...")
    progress(100, "Kriging complete")


def krige_elements(grid, fd: FieldData, chosen: Optional[Sequence[int]] = None,
                   npoints: Optional[int] = None,
                   variogram: Optional[Semivariogram] = None,
                   drift_order: int = 0, progress=None) -> None:
    """Krige a value at the centroid of every (chosen) element and
    store in grid.eprop."""
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    if not grid.eprop:
        grid.eprop = [0.0] * grid.ne
    elems = chosen if chosen is not None else list(range(1, grid.ne + 1))
    total = len(elems)
    for k, e in enumerate(elems):
        a, b, c = grid.in_[e - 1]
        cx = (grid.x[a - 1] + grid.x[b - 1] + grid.x[c - 1]) / 3.0
        cy = (grid.y[a - 1] + grid.y[b - 1] + grid.y[c - 1]) / 3.0
        est, _, _ = krige_point(fd, cx, cy, npoints=npoints,
                                variogram=variogram, drift_order=drift_order)
        grid.eprop[e - 1] = est
        if k % max(1, total // 20) == 0:
            progress(int(k / max(1, total) * 100), "Kriging elements...")
    progress(100, "Kriging complete")


def test_krig_npoints(grid, fd: FieldData,
                      npts_start: Optional[int] = None,
                      npts_end: Optional[int] = None,
                      variogram: Optional[Semivariogram] = None,
                      drift_order: int = 0,
                      node: Optional[int] = None,
                      path: str = "krig.npoints.dat") -> str:
    """Kriging point-test for one node (Tool menu; nd.f90:854).

    Writes a Tecplot file ``krig.npoints.dat``::

        variables="npoints","nprop","norm","stderr"
        zone t= "<node>"
        npoints  nprop  nprop-nprop(npts_end)  stderr
        ...

    The Fortran iterates ``k = npts_end, npts_start, -5`` (i.e. steps
    of 5 down from the maximum number of points).  ``node`` defaults to
    the first mesh node; returns the path written.
    """
    if fd.npoints < 3:
        raise ValueError("Number of field data points must be "
                         "greater than or equal to 3")
    if npts_start is None:
        npts_start = fd.npoints
    if npts_end is None:
        npts_end = max(3, npts_start % 5 + 5)
    if node is None:
        node = 1
    if node < 1 or node > grid.nn:
        raise ValueError(f"node {node} out of range")
    x, y = grid.x[node - 1], grid.y[node - 1]

    with open(path, "w") as f:
        f.write('variables="npoints","nprop","norm","stderr"\n')
        f.write(f'zone t= "{node}"\n')
        val_norm = None
        for k in range(npts_end, npts_start - 1, -5):
            if k <= 0:
                continue
            est, stderr, _ = krige_point(fd, x, y, npoints=k,
                                         variogram=variogram,
                                         drift_order=drift_order)
            if k == npts_end:
                val_norm = est
            f.write(f" {k} {est:.15g} {est - val_norm:.15g} "
                    f"{stderr:.15g}\n")
    return path
