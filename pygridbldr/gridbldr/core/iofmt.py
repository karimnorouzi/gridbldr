"""File I/O for pygridbldr.

Supports the formats used by the original GRID BUILDER and the files
needed by HydroGeoSphere:

- *.dig   digitised boundaries (area_001.dig style)
- *.gen   mesh generation control file
- *.grd   GRID BUILDER grid (header + .xyc/.in3/.seg/.gbc/.ean/.bni)
- *.2dm   GMS finite-element mesh (triangles / quadrilaterals)
- *.grok  HydroGeoSphere input (generated from area assignment +
          node/element properties)

All node and element numbering in the files is 1-based as in the
original Fortran.
"""
from __future__ import annotations

import os
from typing import List, Optional

from .grid import Grid, AreaProperties


# ======================================================================
# .dig
# ======================================================================
def read_dig(path: str, grid: Optional[Grid] = None) -> Grid:
    """Read a digitised boundary file.

    Format (see import_dig_file in gridbldr.f90):
        title
        plan_view  (T/F)
        xstop ystop
        x y          (outer boundary, terminated by xstop)
        x y ... xstop (zero or more cut boundaries)

    Outer boundary nodes become area 1.
    """
    grid = grid or Grid()
    with open(path) as f:
        grid.title[0] = f.readline().rstrip("\n")
        grid.plan_view = f.readline().strip().split()[0].upper() == "T"
        xstop, ystop = [float(v) for v in f.readline().split()[:2]]

        # outer boundary
        nodes = []
        for line in f:
            xc, yc = [float(v) for v in line.split()[:2]]
            if abs(xc - xstop) <= 1.0e-5 and abs(yc - ystop) <= 1.0e-5:
                break
            # skip duplicate coordinates
            dup = False
            for k, (xn, yn) in enumerate(zip(grid.x, grid.y), start=1):
                if abs(xn - xc) <= 1.0e-20 and abs(yn - yc) <= 1.0e-20:
                    nodes.append(k)
                    dup = True
                    break
            if not dup:
                nodes.append(grid.add_node(xc, yc))
        grid.set_outer_boundary(nodes)
        grid.set_area_boundary(1, nodes)

        # remaining cut boundaries are ignored for meshing (they would be
        # used to split areas)
    return grid


def write_dig(grid: Grid, path: str, area: Optional[int] = None) -> None:
    """Write area boundary (default 1 = outer) as a .dig file."""
    area = area or 1
    bn = grid.bn[area - 1]
    xstop = grid.xmin - 999.0
    ystop = grid.ymin - 999.0
    with open(path, "w") as f:
        f.write(f" Area {area}\n")
        f.write(" T\n")
        f.write(f" {xstop} {ystop}\n")
        for n in bn:
            f.write(f"   {grid.x[n-1]:.15g}  {grid.y[n-1]:.15g}\n")
        f.write(f" {xstop} {ystop}\n")


def write_ob_dig(grid: Grid, prefix: str) -> str:
    """Write the outer boundary as ``prefix_ob.dig``.

    Port of ``ob_2_dig`` (file.f90).
    """
    path = prefix + "_ob.dig"
    xstop = grid.xmin - 999.0
    ystop = grid.ymin - 999.0
    with open(path, "w") as f:
        f.write(f" Outer boundary from {prefix}\n")
        f.write(" T\n" if grid.plan_view else " F\n")
        f.write(f" {xstop} {ystop}\n")
        for n in grid.obn:
            f.write(f"   {grid.x[n-1]:.15g}  {grid.y[n-1]:.15g}\n")
        f.write(f" {xstop} {ystop}\n")
    return path


def write_ob_ordered_node_list(grid: Grid, prefix: str) -> str:
    """Write the outer-boundary ordered node list to
    ``prefix_ob.ordered_node_list``.

    Port of ``ob_2_olist`` (file.f90).
    """
    path = prefix + "_ob.ordered_node_list"
    with open(path, "w") as f:
        f.write(f"! Outer boundary from {prefix}\n")
        for n in grid.obn:
            f.write(f"{n}\n")
    return path


def write_area_dig_series(grid: Grid, prefix: str = "area") -> List[str]:
    """Write each area boundary as ``area_001.dig``, ``area_002.dig`` ....

    Port of the Tool menu ``All area bn as .DIG`` option.
    """
    paths = []
    for a in range(1, grid.area + 1):
        path = f"{prefix}_{a:03d}.dig"
        write_dig(grid, path, area=a)
        paths.append(path)
    return paths


# ======================================================================
# .gen
# ======================================================================
def save_gendat(grid: Grid, path: str) -> None:
    """Write a GRID BUILDER .gen file (mesh generation control).

    Mirrors the save_gendat format used by the Fortran program.
    """
    with open(path, "w") as f:
        f.write(grid.title[0] + "\n")
        f.write(f" {grid.nn}  {grid.area}\n")
        f.write(" " + ("T" if grid.plan_view else "F") + "\n")
        f.write(f" {grid.xmin:.15g}  {grid.xmax:.15g}  "
                f"{grid.ymin:.15g}  {grid.ymax:.15g}\n")
        f.write(" 1.0\n")                    # scr_ratio
        f.write(" 0.0\n")                    # segl_user
        for i in range(grid.nn):
            f.write(f"  {grid.x[i]:.15g}  {grid.y[i]:.15g}\n")
        if grid.obn:
            f.write(f" {len(grid.obn)-1}\n")
            f.write(" " + " ".join(str(n) for n in grid.obn) + "\n")
        else:
            f.write(" 0\n 0\n")
        # nbn_max
        f.write(f" {max((len(bn) - 1 for bn in grid.bn), default=0)}\n")
        for a in range(1, grid.area + 1):
            bn = grid.bn[a - 1]
            if grid.plan_view:
                f.write(f" {grid.elength[a-1]:.8g}\n")
            else:
                f.write(f" {grid.elength[a-1]:.8g} "
                        f"{grid.y_elength[a-1]:.8g}\n")
            f.write(f" {grid.stretch_factor[a-1]:.8g}\n")
            f.write(f" {grid.ndrop_rate[a-1]}\n")
            f.write(" T\n" if grid.hole[a - 1] else " F\n")
            f.write(f" {len(bn)-1}\n")
            f.write(" " + " ".join(str(n) for n in bn) + "\n")


class _Tokens:
    """Line-buffered token reader that transparently joins wrapped
    Fortran list-directed output lines."""

    def __init__(self, path):
        self._f = open(path)
        self._buf = []
        self._eof = False
        # Preserve the first line (title) for the caller
        self.title = self._f.readline().rstrip("\n")

    def _fill(self):
        if self._buf or self._eof:
            return
        for line in self._f:
            toks = line.split()
            if toks:
                self._buf = toks
                return
        self._eof = True

    def take(self, n):
        """Return the next n tokens (strings)."""
        out = []
        while len(out) < n:
            self._fill()
            if self._eof:
                raise EOFError("unexpected end of file")
            take = min(n - len(out), len(self._buf))
            out.extend(self._buf[:take])
            self._buf = self._buf[take:]
        return out

    def int(self):
        return int(self.take(1)[0])

    def flt(self):
        return float(self.take(1)[0])

    def bool(self):
        return self.take(1)[0].upper() == "T"

    def close(self):
        self._f.close()


def read_gendat(path: str) -> Grid:
    """Read a .gen mesh-generation control file."""
    grid = Grid()
    tk = _Tokens(path)
    try:
        grid.title[0] = tk.title
        nn_in = tk.int()
        area_in = tk.int()
        grid.plan_view = tk.bool()
        xmin = tk.flt(); xmax = tk.flt()
        ymin = tk.flt(); ymax = tk.flt()
        scr_ratio = tk.flt()
        segl_user = tk.flt()

        for _ in range(nn_in):
            xc = tk.flt(); yc = tk.flt()
            grid.add_node(xc, yc)

        onbn = tk.int()
        obn = [tk.int() for _ in range(onbn + 1)]
        if obn:
            grid.set_outer_boundary(obn[:-1])

        nbn_max = tk.int()
        for a in range(1, area_in + 1):
            if grid.plan_view:
                elength = tk.flt()
                y_elength = elength
            else:
                elength = tk.flt(); y_elength = tk.flt()
            stretch = tk.flt()
            ndrop = tk.int()
            hole = tk.bool()
            nbn = tk.int()
            lst = [tk.int() for _ in range(nbn + 1)]
            grid.set_area_boundary(a, lst[:-1])
            grid.set_area_props(
                a, AreaProperties(elength, y_elength, stretch, ndrop, hole))

        # synchronise node flags with boundary membership
        grid._sync_flags()
    finally:
        tk.close()
    return grid


# ======================================================================
# .grd  (GRID BUILDER native format) - header only + companion files
# ======================================================================
import struct as _struct

# Flag bit numbers (Gb_mod.f90)
CHOSEN = 0
B_1ST_TYPE = 1
B_2ND_TYPE = 2
B_3RD_TYPE = 3
OUT_BNDY = 10
ANY_BNDY = 11
WELL = 12
VEC_PLOTTED = 13


def _wr_record(f, payload: bytes) -> None:
    """Write one sequential-unformatted record: [len][payload][len]."""
    f.write(_struct.pack("<i", len(payload)))
    f.write(payload)
    f.write(_struct.pack("<i", len(payload)))


def _rd_record(f) -> bytes:
    """Read one sequential-unformatted record, return payload bytes."""
    n = _struct.unpack("<i", f.read(4))[0]
    payload = f.read(n)
    _struct.unpack("<i", f.read(4))          # trailing length marker
    return payload


def save_grid_binary(grid: Grid, prefix: str) -> List[str]:
    """Save the mesh in GRID BUILDER's native binary format.

    Writes: prefix.grd (header text) plus the companion binary files
    .xyc/.in3/.seg/.gbc/.ean/.bni exactly as the original Fortran
    ``save_grid`` does: every Fortran ``write`` produces one
    sequential-unformatted record ``[int32 n][n bytes payload][int32 n]``
    (n = number of payload bytes).  Integers are 4-byte little-endian,
    real*8 are IEEE doubles, real*4 are IEEE floats, logicals are the
    Fortran ``.TRUE.`` = -1 (0xFFFFFFFF) / ``.FALSE.`` = 0 int32 values.
    """
    files_written = []

    # -- header .grd -------------------------------------------------
    with open(prefix + ".grd", "w") as f:
        f.write(" T  ! binary/ascii mode\n")
        for t in grid.title:
            f.write(f" {t}\n")
        f.write(" T  ! plan-view/cross-section\n" if grid.plan_view
                else " F  ! plan-view/cross-section\n")
        f.write(f" {grid.nn}  ! number of nodes \n")
        f.write(f" {grid.ne}  ! number of elements \n")
        f.write(f" {1}  ! bandwidth \n")
        f.write(f" {grid.area}  ! number of areas \n")
        f.write(f" {grid.xmin}  ! grid x minimum\n")
        f.write(f" {grid.xmax}  ! grid x maximum\n")
        f.write(f" {grid.ymin}  ! grid y minimum\n")
        f.write(f" {grid.ymax}  ! grid y maximum\n")
        for name, val in (("sx", 1.0), ("tx", 0.0), ("sy", 1.0),
                          ("ty", 0.0), ("cx", 1.0), ("cy", 0.8),
                          ("accx", 1.0e-5), ("accy", 1.0e-5)):
            f.write(f" {val}  ! {name}\n")
        f.write(" 0  ! extra header fields (minimal)\n")
    files_written.append(prefix + ".grd")

    # -- .xyc (nodes) ------------------------------------------------
    with open(prefix + ".xyc", "wb") as f:
        _wr_record(f, _struct.pack("<i", grid.nn))
        _wr_record(f, _struct.pack("<" + "d" * (2 * grid.nn),
                                   *[v for xy in zip(grid.x, grid.y)
                                     for v in xy]))
    files_written.append(prefix + ".xyc")

    # -- .in3 (elements) ---------------------------------------------
    with open(prefix + ".in3", "wb") as f:
        _wr_record(f, _struct.pack("<i", grid.ne))
        _wr_record(f, _struct.pack("<" + "i" * (3 * grid.ne),
                                   *[c for e in grid.in_ for c in e]))
    files_written.append(prefix + ".in3")

    # -- .seg (segments) ---------------------------------------------
    # The Fortran writes *every unique edge of the triangulation*:
    #   write(8) nseg
    #   write(8) (seg_node(j,1),seg_node(j,2),j=1,nseg)   element 1&2 of edge
    #   write(8) (seg_el (j,1),seg_el (j,2),j=1,nseg)     the two element #s
    # (not just the area-boundary segments).
    segs = grid.edge_segments()
    with open(prefix + ".seg", "wb") as f:
        _wr_record(f, _struct.pack("<i", len(segs)))
        _wr_record(f, _struct.pack("<" + "i" * (2 * len(segs)),
                                   *[v for s in segs for v in s[:2]]))
        _wr_record(f, _struct.pack("<" + "i" * (2 * len(segs)),
                                   *[v for s in segs for v in s[2:]]))
    files_written.append(prefix + ".seg")

    # -- .gbc (flags + bc values) ------------------------------------
    nseg = len(segs)
    with open(prefix + ".gbc", "wb") as f:
        for i in range(grid.nn):
            _wr_record(f, _struct.pack("<i",
                        grid.node_flag[i] if i < len(grid.node_flag) else 0))
        ef = grid.elem_flag if len(grid.elem_flag) == grid.ne else [0]*grid.ne
        for i in range(grid.ne):
            _wr_record(f, _struct.pack("<i", ef[i]))
        sf = grid.seg_flag if len(grid.seg_flag) == nseg else [0]*nseg
        for i in range(nseg):
            _wr_record(f, _struct.pack("<i", sf[i]))
        _wr_record(f, _struct.pack("<" + "f" * (3 * grid.nn),
                                   *[v for t in zip(
                                       (grid.bc_1 if len(grid.bc_1) == grid.nn
                                        else [0.0]*grid.nn),
                                       (grid.bc_2 if len(grid.bc_2) == grid.nn
                                        else [0.0]*grid.nn),
                                       (grid.bc_3 if len(grid.bc_3) == grid.nn
                                        else [0.0]*grid.nn))
                                     for v in t]))
    files_written.append(prefix + ".gbc")

    # -- .ean (element area numbers) ---------------------------------
    with open(prefix + ".ean", "wb") as f:
        _wr_record(f, _struct.pack("<" + "i" * grid.ne, *grid.el_area))
    files_written.append(prefix + ".ean")

    # -- .bni (boundary node lists) ----------------------------------
    # bs(i) hold the segment-number list of area i (make_bnd_segs)
    segindex = {}                       # (n1,n2) or (n2,n1) -> seg number
    for j, s in enumerate(segs, start=1):
        key = min(s[0], s[1]), max(s[0], s[1])
        segindex.setdefault(key, j)
    with open(prefix + ".bni", "wb") as f:
        _wr_record(f, _struct.pack("<i", len(grid.obn) - 1 if grid.obn else 0))
        ob = grid.obn if grid.obn else [0]
        _wr_record(f, _struct.pack("<" + "i" * len(ob), *ob))
        for a in range(1, grid.area + 1):
            bn = grid.bn[a - 1] if a <= len(grid.bn) else [1, 1]
            hole = grid.hole[a - 1] if a <= len(grid.hole) else False
            pa = grid.plot_area[a - 1] if a <= len(grid.plot_area) else True
            _wr_record(f, _struct.pack("<i", -1 if hole else 0))
            _wr_record(f, _struct.pack("<i", -1 if pa else 0))
            _wr_record(f, _struct.pack("<i", len(bn) - 1))
            _wr_record(f, _struct.pack("<" + "i" * len(bn), *bn))
            lst = []
            for k in range(len(bn) - 1):
                if bn[k] == 0 or bn[k + 1] == 0:
                    continue
                key = min(bn[k], bn[k + 1]), max(bn[k], bn[k + 1])
                if key in segindex:
                    lst.append(segindex[key])
            # Fortran writes bs(i,0:nbs(i)) with bs(i,0)=0 dummy entry
            _wr_record(f, _struct.pack("<i", len(lst)))
            _wr_record(f, _struct.pack("<" + "i" * (len(lst) + 1),
                                       *([0] + lst)))
    files_written.append(prefix + ".bni")

    return files_written


def read_grid_binary(prefix: str) -> Grid:
    """Read a GRID BUILDER native grid (header + companion files)."""
    grid = Grid()
    # header
    header = {}
    with open(prefix + ".grd") as f:
        binary = f.readline().split()[0]
        grid.title = [f.readline().rstrip("\n") for _ in range(3)]
        grid.plan_view = f.readline().split()[0].upper() == "T"
        nn, ne, nb, area = (int(f.readline().split()[0]) for _ in range(4))
        fields = {}
        for line in f:
            parts = line.split("!")
            if parts:
                toks = parts[0].split()
                if toks:
                    try:
                        fields[len(fields)] = float(toks[0])
                    except ValueError:
                        pass
    # read .xyc
    with open(prefix + ".xyc", "rb") as f:
        n = _struct.unpack("<i", _rd_record(f))[0]
        assert n == nn, f".xyc nn={n} header nn={nn}"
        arr = _struct.unpack("<" + "d" * (2 * n), _rd_record(f))
        for i in range(n):
            grid.add_node(arr[2 * i], arr[2 * i + 1])
    # read .in3
    with open(prefix + ".in3", "rb") as f:
        n = _struct.unpack("<i", _rd_record(f))[0]
        assert n == ne, f".in3 ne={n} header ne={ne}"
        arr = _struct.unpack("<" + "i" * (3 * n), _rd_record(f))
        for i in range(n):
            grid.add_element(arr[3 * i], arr[3 * i + 1], arr[3 * i + 2])
    # read .ean
    with open(prefix + ".ean", "rb") as f:
        arr = _struct.unpack("<" + "i" * grid.ne, _rd_record(f))
        for i in range(grid.ne):
            grid.el_area[i] = arr[i]
    # read .seg -> nseg (so .bni bs lists can be validated)
    segs = None
    if os.path.exists(prefix + ".seg"):
        with open(prefix + ".seg", "rb") as f:
            nseg = _struct.unpack("<i", _rd_record(f))[0]
            sn = _struct.unpack("<" + "i" * (2 * nseg), _rd_record(f))
            se = _struct.unpack("<" + "i" * (2 * nseg), _rd_record(f))
        # seg_el holds the two elements sharing the edge (0 on the boundary)
        segs = [[sn[2 * i], sn[2 * i + 1], se[2 * i], se[2 * i + 1]]
                for i in range(nseg)]
        grid._edge_segs = segs
    # read .gbc
    if os.path.exists(prefix + ".gbc"):
        with open(prefix + ".gbc", "rb") as f:
            flags = []
            for _ in range(nn):
                flags.append(_struct.unpack("<i", _rd_record(f))[0])
            for i in range(grid.nn):
                grid.node_flag[i] = flags[i]
            grid.elem_flag = [
                _struct.unpack("<i", _rd_record(f))[0] for _ in range(ne)]
            grid.seg_flag = [
                _struct.unpack("<i", _rd_record(f))[0]
                for _ in range(nseg if segs is not None else 0)]
            arr = _struct.unpack("<" + "f" * (3 * nn), _rd_record(f))
            for i in range(nn):
                grid.bc_1[i] = arr[3 * i]
                grid.bc_2[i] = arr[3 * i + 1]
                grid.bc_3[i] = arr[3 * i + 2]
    # read .bni
    with open(prefix + ".bni", "rb") as f:
        onbn = _struct.unpack("<i", _rd_record(f))[0]
        obn = _struct.unpack("<" + "i" * (onbn + 1), _rd_record(f))
        if obn:
            grid.set_outer_boundary(list(obn)[1:])
        grid.bs = []
        for a in range(1, area + 1):
            hole = _struct.unpack("<i", _rd_record(f))[0] != 0
            plot = _struct.unpack("<i", _rd_record(f))[0] != 0
            nbn = _struct.unpack("<i", _rd_record(f))[0]
            lst = _struct.unpack("<" + "i" * (nbn + 1), _rd_record(f))
            nbs = _struct.unpack("<i", _rd_record(f))[0]
            bs = _struct.unpack("<" + "i" * (nbs + 1), _rd_record(f))
            grid.set_area_boundary(a, list(lst))
            grid.hole[a - 1] = hole
            grid.plot_area[a - 1] = plot
            grid.bs.append(list(bs[1:]))   # drop bs(.,0)=0 dummy entry
    return grid


def _why_import():   # documented: read_grid_binary reads files written by
    return "Grid.bn keeps bn[a][0]==bn[a][-1]; obn wraps like Fortran"


# ======================================================================
# .2dm GMS
# ======================================================================
def write_2dm(grid: Grid, path: str, quads: bool = False) -> None:
    """Write a GMS/MODFLOW-style .2dm mesh file.

    ``quads``: if True, pairs of triangles are merged into quadrilaterals
    (write_2D_mesh_to_gms_quads).
    """
    if quads:
        with open(path, "w") as f:
            f.write("MESH2D\n")
            f.write("T1 Written by Grid Builder (pygridbldr)\n")
            f.write("T2 write_2D_mesh_to_gms_quads\n")
            f.write("T3 GMS finite element grid quads\n")
            for i in range(1, grid.ne, 2):
                e = grid.in_[i - 1]
                e2 = grid.in_[i]
                i1, i2 = e[0], e[1]
                i3 = e2[1]
                i4 = e2[2]
                f.write(f"E4Q {(i-1)//2 + 1} {i1} {i2} {i3} {i4} "
                        f"{grid.el_area[i-1]}\n")
            for i in range(1, grid.nn + 1):
                f.write(f"ND {i} {grid.x[i-1]:.17e} {grid.y[i-1]:.17e} "
                        f"{grid.nprop_at(i):.8e}\n")
    else:
        with open(path, "w") as f:
            f.write("MESH2D\n")
            f.write("T1 Written by Grid Builder (pygridbldr)\n")
            f.write("T2 write_2D_mesh_to_gms\n")
            f.write("T3 GMS finite element grid\n")
            for i, e in enumerate(grid.in_, start=1):
                f.write(f"E3T {i} {e[0]} {e[1]} {e[2]} "
                        f"{grid.el_area[i-1]}\n")
            for i in range(1, grid.nn + 1):
                f.write(f"ND {i} {grid.x[i-1]:.17e} {grid.y[i-1]:.17e} "
                        f"{grid.nprop_at(i):.8e}\n")


def read_2dm(path: str) -> Grid:
    """Read a GMS .2dm file (E3T triangles / E4Q quads / ND nodes)."""
    grid = Grid()
    for line in open(path):
        line = line.strip()
        if not line:
            continue
        toks = line.split()
        if toks[0] == "E3T":
            grid.add_element(int(toks[2]), int(toks[3]), int(toks[4]),
                             int(toks[5]) if len(toks) > 5 else 1)
        elif toks[0] == "E4Q":
            # split quad into two triangles
            i1, i2, i3, i4 = (int(t) for t in toks[2:6])
            grid.add_element(i1, i2, i3, 1)
            grid.add_element(i1, i3, i4, 1)
        elif toks[0] == "ND":
            grid.add_node(float(toks[2]), float(toks[3]))
    return grid


# ======================================================================
# HydroGeoSphere output (.grok and friends)
# ======================================================================
def write_grok(grid: Grid, prefix: str, layer_elev: Optional[List[float]] = None,
               nprop_name: str = "elevation") -> str:
    """Write HydroGeoSphere input files.

    Produces ``prefix.grok`` containing node/element definitions and a
    ``.props`` file(s) for the material properties.  This is a minimal
    but valid 2-D (plan) mesh description suitable as a starting point
    for HGS.

    If ``nprop`` is populated on the grid (e.g. from a DEM), it is
    written as an ``elevation`` nodal property; otherwise z = 0.
    """
    # --- material/area legend -------------------------------
    areas = sorted({a for a in grid.el_area if a})
    matfile = prefix + ".mprops"
    with open(matfile, "w") as f:
        f.write("DOMAIN TYPE\n"
                "PLANE 2D\n"
                "\n"
                "GENERAL MATERIAL PROPERTIES\n"
                "POROSITY 0.3\n"
                "TORUOSITY 1.0\n"
                "\n"
                "SATURATION\n"
                "LIQUID\n"
                "  SPECIFIC STORAGE 0.0001\n"
                "\n"
                "CONDUCTIVITY\n"
                "TYPE ANISOTROPIC\n"
                "  KXX 1.0e-6  KYY 1.0e-6  KZZ 1.0e-8\n"
                )
    out = []
    out.append("# HydroGeoSphere input written by pygridbldr")
    out.append("GENERAL GRID")
    out.append(f"  NODES {grid.nn} ELEMENTS {grid.ne} PLANE 2D")
    # nodes
    out.append("NODES")
    out.append(f"  NSIDE {grid.nn}  NODESYNC")
    with open(prefix + ".xyc", "w") as f:
        for i in range(grid.nn):
            z = grid.nprop_at(i + 1)
            f.write(f"{grid.x[i]:.15g} {grid.y[i]:.15g} {z:.6g}\n")
    out.append(f"  NODE FILE {prefix}.xyc")
    # elements
    out.append("ELEMENTS")
    out.append(f"  ESIDE {grid.ne} ELEMSYNC")
    with open(prefix + ".in3", "w") as f:
        for e in grid.in_:
            f.write(f"{e[0]} {e[1]} {e[2]}\n")
    out.append(f"  ELEMENT FILE {prefix}.in3")
    # areas -> material
    with open(prefix + ".ean", "w") as f:
        for a in grid.el_area:
            f.write(f"{a}\n")
    out.append(f"  AREA FILE {prefix}.ean")
    out.append("  MATERIAL FILE " + matfile)
    out.append("END GENERAL GRID")
    out.append("\nGENERATE GRID SNAPSHOT")
    out.append("  SNAPSHOT ALL\n")
    path = prefix + ".grok"
    with open(path, "w") as f:
        f.write("\n".join(out) + "\n")
    return path


# ======================================================================
# TECPLOT
# ======================================================================
def write_tecplot(grid: Grid, path: str, quads: bool = False,
                  prop=None) -> None:
    """Write a Tecplot ASCII FE-mesh file."""
    if prop is None:
        prop = grid.nprop if grid.nprop else [0.0] * grid.nn
    ne_out = grid.ne // 2 if quads else grid.ne
    et = "QUADRILATERAL" if quads else "TRIANGLE"
    with open(path, "w") as f:
        f.write('VARIABLES=, "X", "Y", "Z"\n')
        f.write(f'ZONE T="mesh",F=FEPOINT,ET={et},N={grid.nn},E={ne_out}\n')
        for i in range(grid.nn):
            f.write(f"{grid.x[i]:.12g} {grid.y[i]:.12g} {prop[i]:.12g}\n")
        if quads:
            for i in range(1, grid.ne, 2):
                e = grid.in_[i - 1]
                e2 = grid.in_[i]
                f.write(f"{e[0]} {e[1]} {e2[1]} {e2[2]}\n")
        else:
            for e in grid.in_:
                f.write(f"{e[0]} {e[1]} {e[2]}\n")


# ======================================================================
# OpenDX (.dx)  (nd.f90 surface_to_opendx)
# ======================================================================
def write_opendx(grid: Grid, path: str, dx: float = 0.0,
                 dy: float = 0.0, prop=None) -> str:
    """Write the chosen part of the mesh as an OpenDX field file.

    Only elements whose three nodes are all *chosen* are written (and,
    transitively, their nodes).  This matches ``surface_to_opendx`` in
    nd.f90: the used nodes are renumbered compactly and the mesh becomes
    an irregular-positions/irregular-connections field::

        object 1 class array type float rank 1 shape 3 items <nn_u> data follows
          x+dx y+dy nprop
        ...
        object 2 class array type int rank 1 shape 3 items <ne_u> data follows
          i1-1 i2-1 i3-1
        ...
        attribute "element type" string "triangles"
        attribute "ref" string "positions"
        object "irregular positions irregular connections" class field
        component "positions" value 1
        component "connections" value 2

    ``dx``/``dy`` are coordinate offsets (the Fortran hard-coded
    ``+295000.``/``+5570000.``; we default to 0 and let the caller pass
    the UTM offset).  Returns ``path``.
    """
    if prop is None:
        prop = grid.nprop if grid.nprop else [0.0] * grid.nn
    use_n = [False] * grid.nn
    use_e = [False] * grid.ne
    for i, ele in enumerate(grid.in_):
        if all(grid.node_flag[n - 1] & (1 << CHOSEN) for n in ele):
            use_e[i] = True
            for n in ele:
                use_n[n - 1] = True
    trunc_index = [0] * grid.nn
    nn_u = 0
    for i in range(grid.nn):
        if use_n[i]:
            nn_u += 1
            trunc_index[i] = nn_u
    ne_u = sum(use_e)
    with open(path, "w") as f:
        f.write(f"object 1 class array type float rank 1 shape 3 items "
                f"{nn_u} data follows\n")
        for j in range(grid.nn):
            if use_n[j]:
                f.write(f"{grid.x[j] + dx:20.8g}{grid.y[j] + dy:20.8g}"
                        f"{prop[j]:20.8g}\n")
        f.write(f"object 2 class array type int rank 1 shape 3 items "
                f"{ne_u} data follows\n")
        for l in range(grid.ne):
            if use_e[l]:
                ele = grid.in_[l]
                f.write(f"{trunc_index[ele[0]-1]-1:10d}"
                        f"{trunc_index[ele[1]-1]-1:10d}"
                        f"{trunc_index[ele[2]-1]-1:10d}\n")
        f.write('attribute "element type" string "triangles"\n')
        f.write('attribute "ref" string "positions"\n')
        f.write('object "irregular positions irregular connections" '
                'class field\n')
        f.write('component "positions" value 1\n')
        f.write('component "connections" value 2\n')
    return path


# ======================================================================
# helpers
# ======================================================================
def default_extension(fmt: str) -> str:
    return {".dig": "dig", ".gen": "gen", ".grd": "grd", ".2dm": "2dm",
            ".grok": "grok", ".tec": "tec.dat"}.get(fmt, fmt)
