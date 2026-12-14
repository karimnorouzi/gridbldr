"""Field data (GRID BUILDER Chapter 6.6).

A set of field data is a list of X, Y, value triples at arbitrary
locations (not necessarily mesh nodes).  It is used as input to the
kriging interpolation (``core.krige``).

The .fld file format (matching the Fortran ``save_field_data`` /
``get_field_data``)::

    title / descriptor line
    npoints  ['! comment']
    x y value
    x y value
    ...

Semivariogram information is stored with the field data set (in memory
and in the .fld file written by the original program).  We keep the
variogram parameters as an attribute ``variogram`` (see
:class:`Semivariogram` in ``core.krige``) so the two modules depend
only in one direction (field data does not import krige).
"""
from __future__ import annotations

import math
from typing import Dict, List, Optional, Sequence, Tuple


class Semivariogram:
    """A best-fit semivariogram model for a field data set.

    Models (GRID BUILDER Chapter 6.6):
        linear:     gamma(h) = alpha*h          for h < a
                    gamma(h) = sigma2           for h >= a
        spherical:  gamma(h) = sigma2*(1.5 h/a - 0.5 (h/a)^3)
        exponential:gamma(h) = sigma2*(1 - exp(-h/a))
        gaussian:   gamma(h) = sigma2*(1 - exp(-(h/a)^2))
        x_corr:     gamma(s) = sigma2*(1 - exp(-sqrt((s1/l1)^2 +
                                   (s2/l2)^2)))

    ``sigma2`` is the variance (sill), ``a`` the range and ``alpha`` the
    slope (for the linear model).
    """

    MODELS = ("linear", "spherical", "exponential", "gaussian", "x_corr")

    def __init__(self, model: str = "linear",
                 slope: float = 1.0,           # alpha (linear)
                 sigma2: float = 1.0,          # variance / sill
                 range_: float = 1.0,          # a
                 lambda1: float = 1.0,         # X correlation length
                 lambda2: float = 1.0):        # Y correlation length
        if model not in self.MODELS:
            raise ValueError(f"unknown variogram model {model!r}")
        self.model = model
        self.slope = float(slope)          # alpha
        self.sigma2 = float(sigma2)        # variance
        self.range = float(range_)
        self.lambda1 = float(lambda1)
        self.lambda2 = float(lambda2)

    def __call__(self, hx: float, hy: float = 0.0) -> float:
        """Evaluate the semivariogram at lag (hx, hy)."""
        m = self.model
        if m == "linear":
            h = math.hypot(hx, hy)
            if self.range > 0 and h >= self.range:
                return self.sigma2
            return self.slope * h
        if m == "spherical":
            h = math.hypot(hx, hy)
            a = self.range if self.range > 0 else 1e-12
            if h >= a:
                return self.sigma2
            r = h / a
            return self.sigma2 * (1.5 * r - 0.5 * r ** 3)
        if m == "exponential":
            h = math.hypot(hx, hy)
            a = self.range if self.range != 0 else 1e-12
            return self.sigma2 * (1.0 - math.exp(-h / a))
        if m == "gaussian":
            h = math.hypot(hx, hy)
            a = self.range if self.range != 0 else 1e-12
            return self.sigma2 * (1.0 - math.exp(-(h / a) ** 2))
        if m == "x_corr":
            l1 = self.lambda1 if self.lambda1 != 0 else 1e-12
            l2 = self.lambda2 if self.lambda2 != 0 else 1e-12
            s = math.sqrt((hx / l1) ** 2 + (hy / l2) ** 2)
            return self.sigma2 * (1.0 - math.exp(-s))
        raise ValueError(self.model)

    def to_dict(self) -> Dict[str, float]:
        return {
            "model": self.model,
            "slope": self.slope,
            "sigma2": self.sigma2,
            "range": self.range,
            "lambda1": self.lambda1,
            "lambda2": self.lambda2,
        }

    @classmethod
    def from_dict(cls, d: Dict) -> "Semivariogram":
        return cls(model=d["model"],
                   slope=float(d.get("slope", 1.0)),
                   sigma2=float(d.get("sigma2", 1.0)),
                   range_=float(d.get("range", 1.0)),
                   lambda1=float(d.get("lambda1", 1.0)),
                   lambda2=float(d.get("lambda2", 1.0)))


class FieldData:
    """A named set of (x, y, value) field-data points."""

    def __init__(self, name: str = ""):
        self.name = name
        self.x: List[float] = []
        self.y: List[float] = []
        self.values: List[float] = []
        self.variogram = Semivariogram()

    # -- data ---------------------------------------------------------
    @property
    def npoints(self) -> int:
        return len(self.x)

    def add(self, x: float, y: float, value: float) -> None:
        self.x.append(float(x))
        self.y.append(float(y))
        self.values.append(float(value))

    def clear(self) -> None:
        self.x.clear()
        self.y.clear()
        self.values.clear()

    def remove_at(self, i: int) -> None:
        """Remove the i-th point (0-based)."""
        self.x.pop(i)
        self.y.pop(i)
        self.values.pop(i)

    def copy_points_from(self, other: "FieldData") -> None:
        self.x = other.x[:]
        self.y = other.y[:]
        self.values = other.values[:]

    def bounds(self):
        if not self.x:
            return (0.0, 0.0, 0.0, 0.0)
        return (min(self.x), max(self.x), min(self.y), max(self.y))

    # -- I/O ----------------------------------------------------------
    def save(self, path: str, include_variogram: bool = True) -> None:
        """Write the field data to a .fld file."""
        with open(path, "w") as f:
            f.write(self.name + "\n")
            f.write(f" {self.npoints}\n")
            for x, y, v in zip(self.x, self.y, self.values):
                f.write(f"   {x:.15g}  {y:.15g}  {v:.15g}\n")
            if include_variogram:
                vg = self.variogram
                f.write(" variogram\n")
                f.write(f"  {vg.model}\n")
                f.write(f"  {vg.slope:.15g}  {vg.sigma2:.15g}  "
                        f"{vg.range:.15g}\n")
                f.write(f"  {vg.lambda1:.15g}  {vg.lambda2:.15g}\n")

    @classmethod
    def load(cls, path: str, grid=None) -> "FieldData":
        """Read a .fld file.  ``grid`` is accepted for API
        compatibility (the original wrote points in global coords)."""
        fd = cls()
        with open(path) as f:
            fd.name = f.readline().rstrip("\n")
            line = f.readline().strip()
            n = 0
            for tok in line.split():
                if tok.isdigit():
                    n = int(tok)
                    break
                # tolerate '! comment' after the count
                if tok.startswith("!"):
                    break
            for _ in range(n):
                line = f.readline()
                if not line:
                    break
                toks = line.replace(",", " ").split()
                if len(toks) < 3:
                    continue
                fd.add(float(toks[0]), float(toks[1]), float(toks[2]))
            # optional trailing variogram section
            for line in f:
                line = line.strip().lower()
                if line.startswith("variogram"):
                    break
            else:
                return fd
            model_line = f.readline().strip()
            if model_line:
                fd.variogram.model = model_line
            vline = f.readline().split()
            if len(vline) >= 3:
                fd.variogram.slope = float(vline[0])
                fd.variogram.sigma2 = float(vline[1])
                fd.variogram.range = float(vline[2])
            vline2 = f.readline().split()
            if len(vline2) >= 2:
                fd.variogram.lambda1 = float(vline2[0])
                fd.variogram.lambda2 = float(vline2[1])
        return fd
