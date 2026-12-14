"""Raster data (GRID BUILDER Chapter 6.8).

Raster data is a rectangular grid of values with uniform spacing in X
and Y, stored in ArcGIS ASCII (.asc) format::

    ncols 480
    nrows 450
    xllcorner 378923
    yllcorner 4072345
    cellsize 30
    nodata_value -32768
    <row 1 values>
    <row 2 values>
    ...

Row 1 is the top of the grid.  Values are in row-major order (top row
first); the number of columns from the header decides the row break.
"""
from __future__ import annotations

import math
from typing import List, Optional, Sequence, Tuple

from .grid import Grid


class Raster:
    """A uniformly spaced raster of values.

    Attributes
    ----------
    ncols, nrows : int
    xll, yll : float         lower-left corner coordinates
    cellsize : float
    nodata : float
    data : list of lists     data[row][col]; row 0 is the *top* row
                             (matches the ArcGIS .asc conventions)
    name : str
    """

    def __init__(self, name: str = ""):
        self.name = name
        self.ncols = 0
        self.nrows = 0
        self.xll = 0.0
        self.yll = 0.0
        self.cellsize = 1.0
        self.nodata = -9999.0
        self.data: List[List[float]] = []

    # ------------------------------------------------------------------
    @property
    def xmax(self) -> float:
        if self.ncols == 0:
            return self.xll
        return self.xll + self.ncols * self.cellsize

    @property
    def ymax(self) -> float:
        if self.nrows == 0:
            return self.yll
        return self.yll + self.nrows * self.cellsize

    def cell_center(self, col: int, row: int) -> Tuple[float, float]:
        """xy of the centre of the cell at (col, row)."""
        x = self.xll + (col + 0.5) * self.cellsize
        y = self.ymax - (row + 0.5) * self.cellsize
        return x, y

    # -- I/O ----------------------------------------------------------
    # The ArcGIS ASCII (.asc) format is handled by the well-tested
    # rasterio AAIGrid driver; a pure-Python fallback keeps the module
    # working when rasterio is not installed.
    def save(self, path: str, fmt: str = "%.8g") -> None:
        try:
            self._save_rasterio(path, fmt)
        except ImportError:
            self._save_ascii(path, fmt)

    def _save_rasterio(self, path: str, fmt: str) -> None:
        import numpy as np
        import rasterio
        from rasterio.transform import from_origin

        data = np.asarray(self.data, dtype="float64")
        if data.size != self.ncols * self.nrows:
            raise ValueError("raster data does not match ncols x nrows")
        north = self.yll + self.nrows * self.cellsize
        with rasterio.open(
                path, "w", driver="AAIGrid",
                width=self.ncols, height=self.nrows, count=1,
                dtype="float64",
                transform=from_origin(self.xll, north,
                                      self.cellsize, self.cellsize),
                nodata=float(self.nodata)) as dst:
            dst.write(data, 1)

    def _save_ascii(self, path: str, fmt: str) -> None:
        with open(path, "w") as f:
            f.write(f"ncols {self.ncols}\n")
            f.write(f"nrows {self.nrows}\n")
            f.write(f"xllcorner {self.xll}\n")
            f.write(f"yllcorner {self.yll}\n")
            f.write(f"cellsize {self.cellsize}\n")
            f.write(f"nodata_value {self.nodata}\n")
            for row in self.data:
                f.write(" ".join(fmt % v for v in row) + "\n")

    @classmethod
    def load(cls, path: str) -> "Raster":
        try:
            return cls._load_rasterio(path)
        except ImportError:
            return cls._load_ascii(path)

    @classmethod
    def _load_rasterio(cls, path: str) -> "Raster":
        import numpy as np
        import rasterio

        with rasterio.open(path) as src:
            data = src.read(1)                  # row 0 = top row (north)
        r = cls(name=path)
        r.ncols, r.nrows = data.shape[1], data.shape[0]
        tr = src.transform
        r.xll = float(tr.c)                     # west edge
        # rasterio AAIGrid: e is the negative north cell size
        cell = abs(float(tr.e))
        r.cellsize = cell if cell > 0 else float(tr.a)
        r.yll = float(tr.f - r.nrows * r.cellsize)
        r.nodata = src.nodata if src.nodata is not None else -9999.0
        r.data = data.tolist()
        return r

    @classmethod
    def _load_ascii(cls, path: str) -> "Raster":
        r = cls(name=path)
        with open(path) as f:
            header = {}
            lines = []
            for line in f:
                line = line.strip()
                if not line:
                    continue
                key = line.split()[0].lower()
                if key in ("ncols", "nrows", "xllcorner", "yllcorner",
                           "cellsize", "nodata_value"):
                    header[key] = float(line.split()[1])
                else:
                    lines.append(line)
            r.ncols = int(header.get("ncols", 0))
            r.nrows = int(header.get("nrows", 0))
            r.xll = header.get("xllcorner", 0.0)
            r.yll = header.get("yllcorner", 0.0)
            r.cellsize = header.get("cellsize", 1.0)
            r.nodata = header.get("nodata_value", -9999.0)
            if r.ncols <= 0 or r.nrows <= 0:
                raise ValueError(f"invalid .asc header in {path}")
            # read values in row-major order (top row first)
            vals: List[float] = []
            for line in lines:
                vals.extend(float(t) for t in line.split())
            if len(vals) != r.ncols * r.nrows:
                raise ValueError(
                    f"{path}: expected {r.ncols * r.nrows} values, "
                    f"found {len(vals)}")
            r.data = [vals[i * r.ncols:(i + 1) * r.ncols]
                      for i in range(r.nrows)]
        return r

    # ------------------------------------------------------------------
    # .e00 (GRID BUILDER raster interchange - dem.f90 read_e00)
    # ------------------------------------------------------------------
    def save_e00(self, path: str, fmt: str = "%.8g") -> None:
        """Write the raster in GRID BUILDER's ``.e00`` text layout:

        ::

            <name>
            <label line (unused on read)>
            <nx> <ny> <ndum> <nodata>
            <cellsize x> <cellsize y>
            <xll> <yll>
            <xmax> <ymax>
            <values, row-major top row first>
        """
        with open(path, "w") as f:
            f.write(self.name + "\n")
            f.write("Raster\n")
            f.write(f" {self.ncols} {self.nrows} 0 {self.nodata:g}\n")
            f.write(f" {self.cellsize} {self.cellsize}\n")
            f.write(f" {self.xll} {self.yll}\n")
            f.write(f" {self.xmax} {self.ymax}\n")
            for row in self.data:
                f.write(" ".join(fmt % v for v in row) + "\n")

    @classmethod
    def load_e00(cls, path: str) -> "Raster":
        """Read a GRID BUILDER ``.e00`` raster (port of dem.f90
        ``read_e00``).

        The first line is treated as the raster name, the second line
        is ignored, the third line holds ``nx ny ndum nodata``, then
        the cell spacing, ``xll yll``, ``xmax ymax`` and finally the
        values (row-major, top row first).
        """
        with open(path) as f:
            name = f.readline().rstrip("\n")
            f.readline()                          # label line (skipped)
            toks = f.readline().split()
            nx, ny = int(toks[0]), int(toks[1])
            nodata = float(toks[3]) if len(toks) > 3 else -9999.0
            toks = f.readline().split()
            xspc = float(toks[0])
            toks = f.readline().split()
            xll, yll = float(toks[0]), float(toks[1])
            f.readline()                          # dxmax/dymax (ignored)
            vals: List[float] = []
            for line in f:
                vals.extend(float(t) for t in line.split())
        if len(vals) != nx * ny:
            raise ValueError(
                f"{path}: expected {nx * ny} values, found {len(vals)}")
        r = cls(name=name)
        r.ncols, r.nrows = nx, ny
        r.xll, r.yll = xll, yll
        r.cellsize = xspc
        r.nodata = nodata
        r.data = [vals[i * nx:(i + 1) * nx] for i in range(ny)]
        return r

    # ------------------------------------------------------------------
    # interpolation
    # ------------------------------------------------------------------
    def locate(self, x: float, y: float):
        """Return (col, row, fx, fy) for bilinear interpolation at (x, y).

        col/row are the indices of the *lower-left* cell containing the
        point; fx/fy in [0,1) are the fractions toward the next cell.
        Returns None if the point is outside the raster.
        """
        if not (self.xll <= x < self.xmax and self.yll <= y < self.ymax):
            return None
        col = int((x - self.xll) / self.cellsize)
        # row 0 is the TOP row: the y index increases upward
        rowUL = int((self.ymax - y) / self.cellsize)
        if col < 0:
            col = 0
        if col >= self.ncols:
            col = self.ncols - 1
        if rowUL < 0:
            rowUL = 0
        if rowUL >= self.nrows:
            rowUL = self.nrows - 1
        fx = (x - (self.xll + col * self.cellsize)) / self.cellsize
        fy = ((self.ymax - rowUL * self.cellsize) - y) / self.cellsize
        return col, rowUL, fx, fy

    def value(self, x: float, y: float, method: str = "bilinear",
              nodata_fill: Optional[float] = None) -> float:
        """Interpolate the raster at (x, y).

        ``method``: "bilinear" (default) or "nearest".
        ``nodata_fill``: value used when a raster cell is NODATA;
        if None and any required cell is NODATA, the nearest non-NODATA
        value is returned (fallback).
        """
        loc = self.locate(x, y)
        if loc is None:
            raise ValueError(f"({x},{y}) outside raster")
        col, rowUL, fx, fy = loc
        if method == "nearest":
            c = col if fx < 0.5 else col + 1
            r = rowUL if fy < 0.5 else rowUL + 1
            if c >= self.ncols:
                c = self.ncols - 1
            if r >= self.nrows:
                r = self.nrows - 1
            v = self.data[r][c]
            if v == self.nodata:
                v = self._nearest_valid(col, rowUL)
            return v
        # bilinear on the 4 surrounding cell corners (cell centres)
        # We use the corner x/y positions of the cell containing the
        # point but the values at the four neighbouring cell centres.
        # Simplified approach: treat the data as a point lattice at the
        # cell centres and bilinearly interpolate between the 4 centres
        # surrounding the point.
        c = col
        r = rowUL
        if c + 1 >= self.ncols:
            c = self.ncols - 2
        if r + 1 >= self.nrows:
            r = self.nrows - 2
        if c < 0:
            c = 0
        if r < 0:
            r = 0
        # corner centres
        x0c, y0c = self.cell_center(c, r)          # top-left cell centre
        x1c, y1c = self.cell_center(c + 1, r)
        x2c, y2c = self.cell_center(c, r + 1)
        x3c, y3c = self.cell_center(c + 1, r + 1)
        # t, u fractions relative to the cell-centre lattice
        denom = (x1c - x0c)
        t = (x - x0c) / denom if denom != 0 else 0.0
        denom2 = (y2c - y0c)
        u = (y - y0c) / denom2 if denom2 != 0 else 0.0
        t = max(0.0, min(1.0, t))
        u = max(0.0, min(1.0, u))

        def get(rr, cc):
            v = self.data[rr][cc]
            if v == self.nodata:
                if nodata_fill is not None:
                    return nodata_fill
                return self._nearest_valid(cc, rr)
            return v

        v00 = get(r, c)
        v10 = get(r, c + 1)
        v01 = get(r + 1, c)
        v11 = get(r + 1, c + 1)
        return (v00 * (1 - t) * (1 - u)
                + v10 * t * (1 - u)
                + v01 * (1 - t) * u
                + v11 * t * u)

    def _nearest_valid(self, col: int, row: int) -> float:
        """Closest cell (by lattice distance) that is not NODATA."""
        best = None
        best_d = None
        for r in range(self.nrows):
            for c in range(self.ncols):
                v = self.data[r][c]
                if v == self.nodata:
                    continue
                d = (r - row) ** 2 + (c - col) ** 2
                if best_d is None or d < best_d:
                    best_d = d
                    best = v
        return best if best is not None else self.nodata


# ======================================================================
# operations
# ======================================================================
def raster_from_field_data(fd, raster: Raster,
                           variogram=None,
                           npoints: Optional[int] = None,
                           progress=None) -> Raster:
    """Create a new raster by kriging field data onto the template
    ``raster`` (Edit/raster -> Create raster by Krigeing field data)."""
    from .krige import krige_point
    from .fielddata import FieldData

    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    out = Raster(name=fd.name + ".asc")
    out.ncols, out.nrows = raster.ncols, raster.nrows
    out.xll, out.yll = raster.xll, raster.yll
    out.cellsize = raster.cellsize
    out.nodata = raster.nodata
    out.data = []
    total = raster.nrows
    for r in range(raster.nrows):
        row = []
        for c in range(raster.ncols):
            x, y = raster.cell_center(c, r)
            est, _, _ = krige_point(fd, x, y, npoints=npoints,
                                    variogram=variogram)
            row.append(est)
        out.data.append(row)
        progress(int((r + 1) / total * 100), "Kriging raster...")
    progress(100, "Raster kriging complete")
    return out


def relax_raster(raster: Raster, passes: int = 1) -> Raster:
    """Average each cell with its 9 neighbours (inclusive).  Each pass
    uses the previous result."""
    out = Raster(name=raster.name)
    out.ncols, out.nrows = raster.ncols, raster.nrows
    out.xll, out.yll = raster.xll, raster.yll
    out.cellsize = raster.cellsize
    out.nodata = raster.nodata
    cur = raster
    for _ in range(passes):
        nxt = [[0.0] * cur.ncols for _ in range(cur.nrows)]
        for r in range(cur.nrows):
            for c in range(cur.ncols):
                vals = []
                for dr in (-1, 0, 1):
                    for dc in (-1, 0, 1):
                        rr, cc = r + dr, c + dc
                        if 0 <= rr < cur.nrows and 0 <= cc < cur.ncols:
                            v = cur.data[rr][cc]
                            if v != cur.nodata:
                                vals.append(v)
                if vals:
                    nxt[r][c] = sum(vals) / len(vals)
                else:
                    nxt[r][c] = cur.nodata
        cur = Raster(name=raster.name)
        cur.ncols, cur.nrows = out.ncols, out.nrows
        cur.xll, cur.yll = out.xll, out.yll
        cur.cellsize = out.cellsize
        cur.nodata = out.nodata
        cur.data = nxt
    out.data = cur.data
    return out


def trim_raster(raster: Raster, xmin: float, xmax: float,
                ymin: float, ymax: float) -> Raster:
    """Trim the raster to the given bounds (Edit/raster ->
    Trim raster to grid)."""
    c0 = int((xmin - raster.xll) / raster.cellsize)
    c1 = int((xmax - raster.xll) / raster.cellsize)
    r0 = int((raster.ymax - ymax) / raster.cellsize)
    r1 = int((raster.ymax - ymin) / raster.cellsize)
    c0, r0 = max(0, c0), max(0, r0)
    c1 = min(raster.ncols - 1, c1 + 1)
    r1 = min(raster.nrows - 1, r1 + 1)
    if c1 <= c0 or r1 <= r0:
        raise ValueError("trim bounds do not intersect the raster")
    out = Raster(name="trimmed_" + raster.name)
    out.ncols = c1 - c0
    out.nrows = r1 - r0
    out.xll = raster.xll + c0 * raster.cellsize
    out.yll = raster.ymax - r1 * raster.cellsize
    out.cellsize = raster.cellsize
    out.nodata = raster.nodata
    out.data = [row[c0:c1] for row in raster.data[r0:r1]]
    return out


def raster_to_nprop(raster: Raster, grid: Grid,
                    chosen: Optional[Sequence[int]] = None,
                    method: str = "bilinear") -> None:
    """Interpolate the raster at every (chosen) node -> grid.nprop."""
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    nodes = chosen if chosen is not None else list(range(1, grid.nn + 1))
    for n in nodes:
        try:
            grid.nprop[n - 1] = raster.value(grid.x[n - 1],
                                             grid.y[n - 1], method=method)
        except ValueError:
            grid.nprop[n - 1] = raster.nodata


def raster_to_eprop(raster: Raster, grid: Grid,
                    chosen: Optional[Sequence[int]] = None,
                    method: str = "bilinear") -> None:
    """Interpolate the raster at every (chosen) element centroid ->
    grid.eprop."""
    if not grid.eprop:
        grid.eprop = [0.0] * grid.ne
    elems = chosen if chosen is not None else list(range(1, grid.ne + 1))
    for e in elems:
        a, b, c = grid.in_[e - 1]
        cx = (grid.x[a - 1] + grid.x[b - 1] + grid.x[c - 1]) / 3.0
        cy = (grid.y[a - 1] + grid.y[b - 1] + grid.y[c - 1]) / 3.0
        try:
            grid.eprop[e - 1] = raster.value(cx, cy, method=method)
        except ValueError:
            grid.eprop[e - 1] = raster.nodata


# ======================================================================
# Edit/raster extras (dem.f90)
# ======================================================================
def raster_to_field_data(raster: Raster, fd) -> None:
    """Interpolate the raster at each field-data point.

    Port of ``raster2fld_data`` (dem.f90): for every point in the
    field-data set a new z value is computed by bilinear interpolation
    onto the raster (points outside the raster get NODATA).  The field
    data name is reset to the raster name.
    """
    from .fielddata import FieldData

    if fd.npoints == 0:
        return
    out: List[float] = []
    for i in range(fd.npoints):
        try:
            out.append(raster.value(fd.x[i], fd.y[i], method="bilinear"))
        except ValueError:
            out.append(raster.nodata)
    fd.values = out
    fd.name = raster.name.rstrip(".asc")


def overlay_to_tecplot_from_raster(raster: Raster, grid: Grid,
                                   overlay, prefix: str,
                                   path: Optional[str] = None) -> str:
    """Interpolate a z value for each overlay point from the raster and
    write a Tecplot ``LINE3D`` geometry file.

    Matches the file name ``prefix.overlay as tecplot geometry.<name>.dat``
    from ``raster2ovr2tecplot`` (dem.f90).
    """
    if path is None:
        path = (f"{prefix}.overlay as tecplot geometry."
                f"{overlay.name}.dat")
    lines: List[str] = []
    for lst in overlay.lists:
        pts = []
        for x, y in lst:
            try:
                z = raster.value(x, y, method="bilinear")
            except ValueError:
                z = raster.nodata
            pts.append((x, y, z))
        if pts:
            lines.append("GEOMETRY T=LINE3D")
            lines.append("1")
            lines.append(str(len(pts)))
            lines.extend(f"{x:.12g} {y:.12g} {z:.12g}"
                         for x, y, z in pts)
    with open(path, "w") as f:
        f.write("\n".join(lines) + "\n")
    return path


def field_data_to_tecplot_from_raster(raster: Raster, fd,
                                      prefix: str,
                                      path: Optional[str] = None) -> str:
    """Interpolate a z value for each field-data point from the raster
    and write a Tecplot ``LINE3D`` geometry file.

    Matches the file name ``prefix.field data as tecplot geometry.
    <name>.dat`` from ``raster2fld2tecplot`` (dem.f90).
    """
    if path is None:
        path = (f"{prefix}.field data as tecplot geometry."
                f"{fd.name}.dat")
    pts = []
    for i in range(fd.npoints):
        x, y = fd.x[i], fd.y[i]
        try:
            z = raster.value(x, y, method="bilinear")
        except ValueError:
            z = raster.nodata
        pts.append((x, y, z))
    with open(path, "w") as f:
        f.write("GEOMETRY T=LINE3D\n")
        f.write("1\n")
        f.write(f"{len(pts)}\n")
        for x, y, z in pts:
            f.write(f"{x:.12g} {y:.12g} {z:.12g}\n")
    return path
