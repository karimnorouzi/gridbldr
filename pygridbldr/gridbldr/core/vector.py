"""Element velocity vectors (GRID BUILDER ``vector.f90`` + HGS export).

Computes average linear groundwater velocities (Darcy or seepage) from
the current ``nprop`` head solution and a HydroGeoSphere ``mprops``
material file (``calc_vel`` in vector.f90):

- :func:`read_mprops`          parse a ``mprops`` material file
- :func:`calc_velocity`        per-element average-velocity vectors
- :func:`save_evec_ascii`      write ``<prefix>.evec.<name>`` ascii
- :func:`read_evec_ascii`      read  an ``.evec.*`` ascii file
- :func:`vectors_to_fld`       write velocity vectors as a field file
- :func:`write_vtk_grid`       export mesh + fields with **meshio**
  (optional dependency; a pure-Python ``.vtk`` legacy fallback is used
  when meshio is not installed)

The finite-element velocity calculation (``calc_vel``) uses the linear
basis shape-function gradients::

    bb = [y2-y3, y3-y1, y1-y2]
    c  = [x3-x2, x1-x3, x2-x1]
    dl = bb1*x1 + bb2*x2 + bb3*x3          (2*area, signed)
    vx = -(Kx/dl) * Σ bb_i * h_i
    vy = -(Ky/dl) * Σ c_i  * h_i
    v  = vx / n,  vy / n                   (if not darcy)

where ``h_i`` are the node head values (``nprop``) and ``Kx, Ky, n`` are
the conductivity and porosity of the element's area (material zone).
"""
from __future__ import annotations

import math
import os
import struct
from typing import Dict, List, Optional, Sequence, Tuple

from .grid import Grid


# ======================================================================
# mprops
# ======================================================================
class MProps:
    """A parsed HGS ``mprops`` material file.

    ``kxx`` / ``kyy`` / ``kzz`` / ``por`` are indexed by *material
    number* (1-based, e.g. ``mprops[1]`` for pattern 1).  The dict
    values are taken from the last ``*_PROPERTIES`` block that matched
    each material number.
    """

    def __init__(self):
        self.kxx: Dict[int, float] = {}
        self.kyy: Dict[int, float] = {}
        self.kzz: Dict[int, float] = {}
        self.por: Dict[int, float] = {}
        self.source = ""

    @property
    def materials(self) -> List[int]:
        return sorted(set(self.kxx) | set(self.kyy) | set(self.por))

    def conductivity(self, mat: int, k_default: float = 1.0e-6) -> Tuple[float, float]:
        """Return (Kx, Ky) for material ``mat``."""
        return (self.kxx.get(mat, k_default),
                self.kyy.get(mat, self.kxx.get(mat, k_default)))

    def porosity(self, mat: int, n_default: float = 0.3) -> float:
        return self.por.get(mat, n_default)


def read_mprops(path: str) -> MProps:
    """Parse a HGS ``mprops`` material-properties file.

    The parser scans for blocks in the standard HGS layout::

        MATERIAL # 1
        ...
        * GENERAL MATERIAL PROPERTIES
          KXX ...  KYY ...  KZZ ...
        ...
        * SATURATION
        *   LIQUID
              SPECIFIC STORAGE ...
        ...
        * CONDUCTIVITY
        *   TYPE ANISOTROPIC
              KXX ...  KYY ...  KZZ ...

    ``KINF`` tokens (and the standalone ``MATERIAL #`` headers, whose
    number is derived from the following block) are handled by tracking
    the most recent ``MATERIAL # n`` marker and the active K-conductivity
    block.  If no ``MATERIAL`` headers are present everything is read
    into material 1 (matching GRID BUILDER's assumption of a single
    material for the demo files).
    """
    mp = MProps()
    mp.source = path
    mat = 1
    section = ""
    known = ("general", "saturation", "conductivity", "porosity",
             "retention", "storage", "velocity", "dispersivity",
             "diffusion", "surface", "et", "transpiration")
    with open(path, errors="replace") as f:
        for raw in f:
            line = raw.split("!", 1)[0].strip()
            if not line:
                continue
            low = line.lower()
            if low.startswith("material") and "#" in low:
                toks = low.replace("#", " ").split()
                try:
                    mat = int(toks[toks.index("#") + 1]
                              if "#" in toks else toks[-1])
                except (ValueError, IndexError):
                    mat = 1
                section = ""
                continue
            if low.startswith("*"):
                word = ""
                for t in low[1:].split():
                    w = t.strip("*")
                    if w:
                        word = w
                        break
                if word in known:
                    section = word
                # sub-* lines (TYPE ANISOTROPIC, LIQUID, ...) keep the
                # current section; they do not reset it
                continue
            toks = line.replace(",", " ").split()
            if not toks:
                continue
            if section in ("conductivity", "general"):
                kv: Dict[str, float] = {}
                i = 0
                while i < len(toks):
                    t = toks[i]
                    if t.upper() in ("KXX", "KYY", "KZZ", "KX", "KY", "KZ"):
                        if i + 1 < len(toks):
                            try:
                                kv[t.upper()] = float(toks[i + 1])
                            except ValueError:
                                kv[t.upper()] = float("inf")
                        i += 2
                    else:
                        i += 1
                if kv:
                    mp.kxx[mat] = kv.get("KXX", kv.get("KX", 0.0))
                    mp.kyy[mat] = kv.get("KYY", kv.get("KY", mp.kxx[mat]))
                    mp.kzz[mat] = kv.get("KZZ", kv.get("KZ", mp.kyy[mat]))
                # POROSITY may appear in the same GENERAL block
                for i, t in enumerate(toks):
                    if t.upper() in ("POROSITY", "POR") and i + 1 < len(toks):
                        try:
                            mp.por[mat] = float(toks[i + 1])
                        except ValueError:
                            pass
                continue
            if section in ("porosity",):
                for i, t in enumerate(toks):
                    if t.upper() in ("POROSITY", "POR") and i + 1 < len(toks):
                        try:
                            mp.por[mat] = float(toks[i + 1])
                        except ValueError:
                            pass
    return mp


# ======================================================================
# velocity
# ======================================================================
def calc_velocity(grid: Grid, mprops: Optional[MProps] = None,
                  darcy: bool = True,
                  k_default: float = 1.0e-6,
                  n_default: float = 0.3,
                  head_at=None) -> List[Tuple[float, float]]:
    """Compute per-element velocity vectors.

    Port of ``calc_vel`` (vector.f90).  ``head_at`` is a callable
    ``head_at(node) -> float`` (defaults to ``grid.nprop``); if the grid
    has no ``nprop`` the head is taken as 0 and the velocities are all
    zero.

    Returns a list of ``ne`` ``(vx, vy)`` tuples (matching the Fortran
    ``evx`` / ``evy`` arrays).
    """
    if mprops is None:
        mprops = MProps()
    if head_at is None:
        head_at = lambda n: (grid.nprop[n - 1] if n <= len(grid.nprop)
                             else 0.0)
    out: List[Tuple[float, float]] = []
    for l in range(grid.ne):
        a, b, c = grid.in_[l]
        x1, y1 = grid.x[a - 1], grid.y[a - 1]
        x2, y2 = grid.x[b - 1], grid.y[b - 1]
        x3, y3 = grid.x[c - 1], grid.y[c - 1]
        bb1, bb2, bb3 = y2 - y3, y3 - y1, y1 - y2
        cc1, cc2, cc3 = x3 - x2, x1 - x3, x2 - x1
        dl = bb1 * x1 + bb2 * x2 + bb3 * x3
        if abs(dl) < 1.0e-30:           # degenerate element
            out.append((0.0, 0.0))
            continue
        h1 = head_at(a)
        h2 = head_at(b)
        h3 = head_at(c)
        mat = grid.el_area[l - 1] if l <= len(grid.el_area) else 1
        kx, ky = mprops.conductivity(mat, k_default)
        vx = -(kx * (bb1 * h1 + bb2 * h2 + bb3 * h3)) / dl
        vy = -(ky * (cc1 * h1 + cc2 * h2 + cc3 * h3)) / dl
        if not darcy:
            por = mprops.porosity(mat, n_default)
            if por != 0:
                vx /= por
                vy /= por
        out.append((vx, vy))
    return out


# ======================================================================
# evec ascii I/O
# ======================================================================
def save_evec_ascii(path: str, ev: Sequence[Tuple[float, float]],
                    name: str = "velocity",
                    plot=None) -> None:
    """Write GRID BUILDER's ``.evec.<name>`` ascii file.

    Layout (``save_evec_file_ascii``)::

        <name>
        vx0 vy0 vx1 vy1 ... vx_{ne-1} vy_{ne-1}
        nvx nvy vscale ascale

    ``plot`` is the optional (``nvx, nvy, vsc, asc``) tuple; default
    values are derived from the vectors.
    """
    if plot is None:
        mags = [math.hypot(vx, vy) for vx, vy in ev]
        vmax = max(mags) if mags else 0.0
        plot = (len(ev), 1, vmax, vmax)
    with open(path, "w") as f:
        f.write(name + "\n")
        f.write(" ".join(f"{vx:.15g} {vy:.15g}" for vx, vy in ev) + "\n")
        f.write(" ".join(f"{p:g}" for p in plot) + "\n")


def read_evec_ascii(path: str, grid: Optional[Grid] = None
                    ) -> Tuple[str, List[Tuple[float, float]], Tuple]:
    """Read GRID BUILDER's ``.evec.<name>`` ascii file.

    Returns ``(name, vectors, plot_params)``.  If the trailing
    ``nvx nvy vsc asc`` line is missing, default plot parameters are
    generated (``read_evec_file_ascii`` behaviour).
    """
    name = ""
    ev: List[Tuple[float, float]] = []
    plot: Optional[Tuple] = None
    with open(path) as f:
        lines = [ln for ln in f if ln.strip()]
    if not lines:
        raise ValueError(f"{path}: empty file")
    name = lines[0].strip()
    if len(lines) >= 2:
        toks = lines[1].replace(",", " ").split()
        for i in range(0, len(toks) - 1, 2):
            try:
                ev.append((float(toks[i]), float(toks[i + 1])))
            except ValueError:
                break
    if len(lines) >= 3:
        pt = lines[2].replace(",", " ").split()
        if len(pt) >= 2:
            try:
                plot = tuple(float(p) for p in pt[:4])
            except ValueError:
                plot = None
    if plot is None:
        mags = [math.hypot(vx, vy) for vx, vy in ev]
        vmax = max(mags) if mags else 0.0
        plot = (len(ev), 1, vmax, vmax)
    return name, ev, plot


def read_evec_binary(path: str, grid: Grid
                     ) -> Tuple[str, List[Tuple[float, float]], Tuple]:
    """Read a binary ``.evec.<name>`` file (``read_evec_file``).

    The Fortran sequential-unformatted layout (``save_e_vec``,
    vector.f90) is three records::

        record 1: character(80) name  (space padded)
        record 2: (evx(i), evy(i), i=1,ne)   ne * 2 * float32
        record 3: nvx_e, nvy_e, vsc_e, asc_e (int32, int32, f32, f32)

    Some example files (e.g. the bundled ``mygrid.evec.flow2d`` demo)
    stop after record 2; record 3 is then generated from the vectors'
    magnitudes (``set_vec_params`` fallback).

    Returns ``(name, vectors, plot_params)`` where ``plot_params`` is
    the ``(nvx, nvy, vsc, asc)`` tuple.
    """
    from .iofmt import _rd_record

    with open(path, "rb") as f:
        name = _rd_record(f).decode("latin-1").rstrip(" \x00")
        data = _rd_record(f)
    ne = grid.ne
    need = 8 * ne
    ev: List[Tuple[float, float]] = []
    plot: Optional[Tuple] = None
    if len(data) >= need:
        arr = struct.unpack("<" + "f" * (2 * ne), data[:need])
        ev = [(arr[2 * i], arr[2 * i + 1]) for i in range(ne)]
        rem = len(data) - need
        if rem >= 16:
            nvx, nvy = struct.unpack_from("<ii", data, need)
            vsc, asc = struct.unpack_from("<ff", data, need + 8)
            plot = (nvx, nvy, vsc, asc)
    else:
        # data record shorter than expected: consume as many pairs as
        # fit (defensive for a mismatched grid)
        n = len(data) // 8
        arr = struct.unpack("<" + "f" * (2 * n), data[:8 * n])
        ev = [(arr[2 * i], arr[2 * i + 1]) for i in range(n)]
    if plot is None:
        mags = [math.hypot(vx, vy) for vx, vy in ev]
        vmax = max(mags) if mags else 0.0
        plot = (len(ev), 1, vmax, vmax)
    return name, ev, plot


# ======================================================================
# velocity -> HGS-ready outputs
# ======================================================================
def vectors_to_fld(grid: Grid, ev: Sequence[Tuple[float, float]],
                   path: str, name: str = "velocity vectors") -> None:
    """Write element velocities to an HGS-compatible ``.fld`` file.

    The HGS ``elevation.fld``-style layout is ``title / npoints /
    (x y value)``; here each element centroid stores one of the two
    velocity components as its value.  Two files are written:
    ``path`` holding the magnitude, ``base_vx.fld`` / ``base_vy.fld``
    holding the components.
    """
    base, ext = os.path.splitext(path)
    data = []
    for l in range(grid.ne):
        a, b, c = grid.in_[l]
        cx = (grid.x[a - 1] + grid.x[b - 1] + grid.x[c - 1]) / 3.0
        cy = (grid.y[a - 1] + grid.y[b - 1] + grid.y[c - 1]) / 3.0
        vx, vy = ev[l]
        data.append((cx, cy, vx, vy))
    for suffix, idx, label in (("", 2, name),
                               ("_vx", 2, "vx"),
                               ("_vy", 3, "vy")):
        with open(base + suffix + ext, "w") as f:
            f.write(label + "\n")
            f.write(f" {len(data)}  ! points\n")
            for cx, cy, vx, vy in data:
                val = vx if idx == 2 else vy
                f.write(f"  {cx:.15g}  {cy:.15g}  {val:.15g}\n")


# ======================================================================
# VTK / meshio export
# ======================================================================
def _vtk_header() -> str:
    return ("# vtk DataFile Version 3.0\n"
            "pygridbldr\n"
            "ASCII\n"
            "DATASET UNSTRUCTURED_GRID\n")


def write_vtk_legacy(grid: Grid, path: str, ev: Optional[Sequence] = None,
                     varname: str = "nprop") -> None:
    """Write a VTK legacy ASCII unstructured-grid file (pure Python).

    Writes nodes, triangles, the element-area field and optionally the
    per-element velocity vectors.  This is the no-dependency fallback
    used when ``meshio`` is not installed.
    """
    with open(path, "w") as f:
        f.write(_vtk_header())
        f.write(f"POINTS {grid.nn} double\n")
        for i in range(grid.nn):
            z = grid.nprop_at(i + 1)
            f.write(f"  {grid.x[i]:.17g} {grid.y[i]:.17g} {z:.17g}\n")
        f.write(f"CELLS {grid.ne} {4 * grid.ne}\n")
        for e in grid.in_:
            f.write(f"  3 {e[0]-1} {e[1]-1} {e[2]-1}\n")
        f.write(f"CELL_TYPES {grid.ne}\n")
        f.write("  " + " 5" * grid.ne + "\n")
        f.write(f"CELL_DATA {grid.ne}\n")
        f.write("SCALARS area int 1\nLOOKUP_TABLE default\n")
        for a in grid.el_area:
            f.write(f"  {a}\n")
        if ev is not None:
            f.write(f"VECTORS {varname} double\n")
            for vx, vy in ev:
                f.write(f"  {vx:.17g} {vy:.17g} 0.0\n")
        f.write(f"POINT_DATA {grid.nn}\n")
        f.write(f"SCALARS {varname}_z double 1\nLOOKUP_TABLE default\n")
        for i in range(grid.nn):
            f.write(f"  {grid.nprop_at(i + 1):.17g}\n")


def write_vtk(grid: Grid, path: str, ev: Optional[Sequence] = None,
              varname: str = "velocity") -> str:
    """Export the mesh (and optional velocity vectors) to VTK.

    Uses the ``meshio`` package when available (giving ``.vtk``,
    ``.vtu``, ``.xdmf`` … support through the extension), otherwise the
    pure-Python legacy VTK writer above.
    """
    if ev is None:
        return write_vtk_legacy(grid, path, None, varname)
    try:
        import meshio
    except ImportError:
        return write_vtk_legacy(grid, path, ev, varname)

    pts = [[grid.x[i], grid.y[i], grid.nprop_at(i + 1)]
           for i in range(grid.nn)]
    cells = [("triangle", [[e[0] - 1, e[1] - 1, e[2] - 1]
                           for e in grid.in_])]
    cdata = {"area": [grid.el_area]}
    pdata = {varname + "_z": [grid.nprop_at(i + 1) for i in range(grid.nn)]}
    if ev:
        cdata[varname] = [[vx, vy, 0.0] for vx, vy in ev]
    mesh = meshio.Mesh(pts, cells, point_data=pdata, cell_data=cdata)
    mesh.write(path)
    return path


# ======================================================================
# matplotlib quiver (optional)
# ======================================================================
def write_quiver_png(grid: Grid, ev: Sequence[Tuple[float, float]],
                     path: str, title: str = "Element velocities",
                     color_by: str = "magnitude") -> None:
    """Render the velocity vectors with matplotlib into ``path``.

    If matplotlib is unavailable the write is skipped (returns False);
    otherwise True.  ``color_by``: "magnitude" (default) or "area".
    """
    try:
        import matplotlib
        matplotlib.use("Agg")
        import matplotlib.pyplot as plt
    except Exception:              # noqa: BLE001
        return False
    mags = [math.hypot(vx, vy) for vx, vy in ev]
    cxs = []
    cys = []
    for l in range(grid.ne):
        a, b, c = grid.in_[l]
        cxs.append((grid.x[a - 1] + grid.x[b - 1] + grid.x[c - 1]) / 3.0)
        cys.append((grid.y[a - 1] + grid.y[b - 1] + grid.y[c - 1]) / 3.0)
    fig, ax = plt.subplots()
    cmap = plt.cm.viridis if color_by == "magnitude" else None
    sc = ax.quiver(cxs, cys, [v[0] for v in ev], [v[1] for v in ev],
                   mags, cmap=cmap)
    if cmap is not None:
        plt.colorbar(sc, ax=ax, label="|v|")
    ax.set_aspect("equal")
    ax.set_title(title)
    fig.savefig(path, dpi=150)
    plt.close(fig)
    return True
