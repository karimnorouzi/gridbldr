"""ASCII-grid and object file I/O (GRID BUILDER ``file.f90``).

Implements the library-side of the File menu:

- ``import_all_ascii``  read an ``.grd.ascii`` header plus the ascii
  companion files ``.xyc.ascii .in3.ascii .seg.ascii .gbc.ascii
  .ean.ascii .bni.ascii``
- ``save_all_ascii``    write the same set
- ``import_imp_file``   read a simple ``.imp`` list (nodes + elements,
  optionally numbered, optional area numbers)
- ``import_gms_2D_mesh`` read a GMS ``.2dm``-style mesh directly (the
  Fortran reader supports ``E3T``/``E4Q`` triangles and ``ND`` nodes)
- nprop / eprop / chosen-node ascii save + read (including the
  trailing contouring-parameter block, as in the Fortran)
- nprop / eprop binary save + read (unformatted: name + values +
  contouring block)

The ``.E00`` Arc/INFO interchange reader lives in :mod:`raster`.
"""
from __future__ import annotations

import os
import struct as _struct
from typing import List, Optional, Tuple

from .grid import Grid, AreaProperties
from .iofmt import _rd_record, _wr_record, CHOSEN


# ======================================================================
# .imp  (import_imp_file, file.f90:1323)
# ======================================================================
class _ImpStream:
    """Whole-file token stream (Fortran list-directed reads are
    stream-oriented: records may be split or joined across lines)."""

    def __init__(self, path):
        self._tok = []
        with open(path) as f:
            for line in f:
                self._tok.extend(line.split())

    def take(self, n):
        out = self._tok[:n]
        del self._tok[:n]
        return out

    def int(self):
        return int(self.take(1)[0])

    def flt(self):
        return float(self.take(1)[0])


def import_imp_file(path: str, node_numbers: bool = True,
                    element_numbers: bool = True,
                    read_area: bool = False, area_numbered: bool = False,
                    plan_view: bool = True) -> Grid:
    """Read a simple list-format ``.imp`` grid file.

    Layout (the interactive Fortran reader asks the user the four
    options; here they are parameters)::

        title
        nn ne
        [k] x y            (one per node - k if node_numbers)
        [k] in1 in2 in3    (one per element - k if element_numbers)
        [k] area           (one per element - if read_area, k if
                            area_numbered)

    ``el_area`` defaults to 1 when ``read_area`` is False.  Fortran
    list-directed files may pack several records onto one line, so the
    reader works on a whole-file token stream.
    """
    grid = Grid()
    with open(path) as f:
        title_line = f.readline().rstrip("\n")
        grid.title[0] = title_line
        ntitle = len(title_line.split())
    stream = _ImpStream(path)
    # skip the title tokens (already consumed above for grid.title),
    # then read the header.
    stream.take(ntitle)
    nn = stream.int()
    ne = stream.int()
    grid.plan_view = plan_view

    for _ in range(nn):
        if node_numbers:
            stream.int()                 # node number k
        x = stream.flt()
        y = stream.flt()
        grid.add_node(x, y)

    for _ in range(ne):
        if element_numbers:
            stream.int()                 # element number k
        a = stream.int()
        b = stream.int()
        c = stream.int()
        grid.add_element(a, b, c)

    if read_area:
        for i in range(ne):
            if area_numbered:
                stream.int()
            grid.el_area[i] = stream.int()
    return grid


def imp_node_options(grid: Grid) -> Tuple[bool, bool, bool, bool]:
    """Heuristic detection of the structural flags for a header line:
    not used by the reader (kept for a GUI that wants to auto-detect)."""
    return True, True, False, False


# ======================================================================
# ascii grid family (.grd.ascii + companion .ascii files)
# ======================================================================
def _read_header_ascii(f) -> Grid:
    """Read the .grd.ascii header block; return the Grid with the
    scaling/plot parameters attached as ``grid.plot_params``."""
    grid = Grid()
    f.readline()                                            # binary_switch
    grid.title = [f.readline().rstrip("\n") for _ in range(3)]
    grid.plan_view = f.readline().split()[0].upper() == "T"
    nn, ne, nb, area = (int(f.readline().split()[0]) for _ in range(4))
    # grid extents (4)
    vals = [float(f.readline().split()[0]) for _ in range(4)]
    # screen extents (4)  gxmin gxmax gymin gymax
    vals += [float(f.readline().split()[0]) for _ in range(4)]
    # scaling + mouse precision (8): sx tx sy ty cx cy accx accy
    vals += [float(f.readline().split()[0]) for _ in range(8)]
    # remainder of the header is plot parameters - captured verbatim so
    # a save_all_ascii round-trip reproduces them byte-for-byte.
    grid._header_tail = []
    for line in f:
        grid._header_tail.append(line)
    grid._nn, grid._ne, grid._area = nn, ne, area
    return grid


def _write_header_ascii(f, grid: Grid) -> None:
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
    # screen extents (Fortran gxmin gxmax gymin gymax)
    for name, val in (("gxmin", grid.xmin), ("gxmax", grid.xmax),
                      ("gymin", grid.ymin), ("gymax", grid.ymax)):
        f.write(f" {val}  ! {name}\n")
    for name, val in (("sx", 1.0), ("tx", 0.0), ("sy", 1.0),
                      ("ty", 0.0), ("cx", 1.0), ("cy", 0.8),
                      ("accx", 1.0e-5), ("accy", 1.0e-5)):
        f.write(f" {val}  ! {name}\n")
    tail = getattr(grid, "_header_tail", None)
    if tail:
        for line in tail:
            f.write(line)
    else:
        f.write(" 0  ! extra header fields (minimal)\n")


def save_all_ascii(grid: Grid, prefix: str) -> List[str]:
    """Write the header and the six ascii companion files"""
    files = []
    with open(prefix + ".grd.ascii", "w") as f:
        _write_header_ascii(f, grid)
    files.append(prefix + ".grd.ascii")

    with open(prefix + ".xyc.ascii", "w") as f:
        f.write(f" {grid.nn}\n")
        for x, y in zip(grid.x, grid.y):
            f.write(f" {x:.17g}  {y:.17g}\n")
    files.append(prefix + ".xyc.ascii")

    with open(prefix + ".in3.ascii", "w") as f:
        f.write(f" {grid.ne}\n")
        for e in grid.in_:
            f.write(f" {e[0]} {e[1]} {e[2]}\n")
    files.append(prefix + ".in3.ascii")

    segs = grid.edge_segments()
    with open(prefix + ".seg.ascii", "w") as f:
        f.write(f" {len(segs)}\n")
        for s in segs:
            f.write(f" {s[0]} {s[1]}\n")
        for s in segs:
            f.write(f" {s[2]} {s[3]}\n")
    files.append(prefix + ".seg.ascii")

    with open(prefix + ".gbc.ascii", "w") as f:
        for i in range(grid.nn):
            f.write(f" {grid.node_flag[i]}\n")
        ef = grid.elem_flag if len(grid.elem_flag) == grid.ne else [0]*grid.ne
        for i in range(grid.ne):
            f.write(f" {ef[i]}\n")
        for i in range(len(segs)):
            sf = grid.seg_flag if len(grid.seg_flag) == len(segs) else [0]*len(segs)
            f.write(f" {sf[i]}\n")
        for i in range(grid.nn):
            f.write(f" {grid.bc_1[i]:.8g} {grid.bc_2[i]:.8g} "
                    f"{grid.bc_3[i]:.8g}\n")
    files.append(prefix + ".gbc.ascii")

    with open(prefix + ".ean.ascii", "w") as f:
        for a in grid.el_area:
            f.write(f" {a}\n")
    files.append(prefix + ".ean.ascii")

    segindex = {}
    segs2 = grid.edge_segments()
    for j, s in enumerate(segs2, start=1):
        key = min(s[0], s[1]), max(s[0], s[1])
        segindex.setdefault(key, j)
    with open(prefix + ".bni.ascii", "w") as f:
        f.write(f" {len(grid.obn)-1 if grid.obn else 0}\n")
        ob = grid.obn if grid.obn else [0]
        f.write(" " + " ".join(str(n) for n in ob) + "\n")
        for a in range(1, grid.area + 1):
            bn = grid.bn[a - 1] if a <= len(grid.bn) else [1, 1]
            hole = grid.hole[a - 1] if a <= len(grid.hole) else False
            pa = grid.plot_area[a - 1] if a <= len(grid.plot_area) else True
            f.write(" T\n" if hole else " F\n")
            f.write(" T\n" if pa else " F\n")
            f.write(f" {len(bn)-1}\n")
            f.write(" " + " ".join(str(n) for n in bn) + "\n")
            lst = []
            for k in range(len(bn) - 1):
                if bn[k] == 0 or bn[k + 1] == 0:
                    continue
                key = min(bn[k], bn[k + 1]), max(bn[k], bn[k + 1])
                if key in segindex:
                    lst.append(segindex[key])
            f.write(f" {len(lst)}\n")
            f.write(" " + " ".join(str(n) for n in [0] + lst) + "\n")
    files.append(prefix + ".bni.ascii")
    return files


def import_all_ascii(prefix: str) -> Grid:
    """Read a grid from its ascii file family (import_all_ascii,
    file.f90:140)."""
    grid = None
    with open(prefix + ".grd.ascii") as f:
        grid = _read_header_ascii(f)
    nn, ne, area = grid._nn, grid._ne, grid._area
    # xyc
    with open(prefix + ".xyc.ascii") as f:
        n = int(f.readline().split()[0])
        for _ in range(n):
            toks = f.readline().split()
            grid.add_node(float(toks[0]), float(toks[1]))
    # in3
    with open(prefix + ".in3.ascii") as f:
        n = int(f.readline().split()[0])
        for _ in range(n):
            toks = f.readline().split()
            grid.add_element(int(toks[0]), int(toks[1]), int(toks[2]))
    # seg
    nseg = 0
    if os.path.exists(prefix + ".seg.ascii"):
        with open(prefix + ".seg.ascii") as f:
            nseg = int(f.readline().split()[0])
            sn = []
            for _ in range(nseg):
                sn.append([int(t) for t in f.readline().split()[:2]])
            se = []
            for _ in range(nseg):
                se.append([int(t) for t in f.readline().split()[:2]])
        grid._edge_segs = [[sn[i][0], sn[i][1], se[i][0], se[i][1]]
                           for i in range(nseg)]
    # gbc
    if os.path.exists(prefix + ".gbc.ascii"):
        with open(prefix + ".gbc.ascii") as f:
            for i in range(grid.nn):
                grid.node_flag[i] = int(f.readline().split()[0])
            grid.elem_flag = [
                int(f.readline().split()[0]) for _ in range(grid.ne)]
            grid.seg_flag = [
                int(f.readline().split()[0]) for _ in range(nseg)]
            for i in range(grid.nn):
                toks = f.readline().split()
                grid.bc_1[i], grid.bc_2[i], grid.bc_3[i] = \
                    (float(t) for t in toks[:3])
    # ean
    if os.path.exists(prefix + ".ean.ascii"):
        with open(prefix + ".ean.ascii") as f:
            for i in range(grid.ne):
                grid.el_area[i] = int(f.readline().split()[0])
    # bni
    if os.path.exists(prefix + ".bni.ascii"):
        with open(prefix + ".bni.ascii") as f:
            onbn = int(f.readline().split()[0])
            obn = [int(t) for t in f.readline().split()]
            if obn:
                grid.obn = obn      # already wrapped: obn[0] == obn[-1]
            grid.bs = []
            for a in range(1, area + 1):
                hole = f.readline().split()[0].upper() == "T"
                plot = f.readline().split()[0].upper() == "T"
                nbn = int(f.readline().split()[0])
                lst = [int(t) for t in f.readline().split()]
                nbs = int(f.readline().split()[0])
                bs = [int(t) for t in f.readline().split()]
                grid.set_area_boundary(a, lst[:-1])
                grid.hole[a - 1] = hole
                grid.plot_area[a - 1] = plot
                grid.bs.append(bs[1:])       # drop the 0 dummy entry
    return grid


# ======================================================================
# Grid .2dm (GMS) -- the Fortran reader also exists; our iofmt.read_2dm
# handles the same E3T/E4Q/ND streams.
# ======================================================================
def import_gms_2D_mesh(path: str) -> Grid:
    """Read a GMS ``.2dm`` file (import_gms_2D_mesh, file.f90:118)."""
    from .iofmt import read_2dm
    return read_2dm(path)


# ======================================================================
# nprop / eprop / chosen  (nd.f90 / el.f90)
# ======================================================================
def _cont_block_lines(cmin, cmax, cint, ncol, contours, fills,
                      do_contours, do_colours, xprop, yprop, pl_sz,
                      pl_ang, nfrmt, cbar, fbar, ncfill, isort) -> str:
    return (f" {cmin:.8g} {cmax:.8g} {cint:.8g} {ncol}\n"
            f" {'T' if contours else 'F'}  {'T' if fills else 'F'}\n"
            f" {'T' if do_contours else 'F'}  "
            f"{'T' if do_colours else 'F'}\n"
            f" {xprop:.8g} {yprop:.8g} {pl_sz:.8g} {pl_ang:.8g}\n"
            f" {nfrmt}\n"
            f" {cbar[0]:.8g} {cbar[1]:.8g} {cbar[2]:.8g} {cbar[3]:.8g}\n"
            f" {cbar[4]:.8g} {cbar[5]:.8g}\n"
            f" {nfrmt}\n"
            f" {fbar[0]:.8g} {fbar[1]:.8g} {fbar[2]:.8g} {fbar[3]:.8g}\n"
            f" {fbar[4]:.8g} {fbar[5]:.8g}\n"
            f" {nfrmt}\n"
            f" {ncfill}\n"
            f" {isort}\n")


def save_nprop_ascii(grid: Grid, path: str, name: str = "nprop",
                     cmin=None, cmax=None, cint=None, ncol=16,
                     contours=True, fills=False, do_contours=True,
                     do_colours=True) -> None:
    """Write ``.nprop.`` ascii (save_nprp_file_ascii)."""
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    vals = grid.nprop
    if cmin is None:
        cmin, cmax, cint = min(vals), max(vals), (max(vals) - min(vals)) / ncol if vals and max(vals) > min(vals) else 1.0
    with open(path, "w") as f:
        f.write(name + "\n")
        f.write(" " + "  ".join(f"{v:.8g}" for v in vals) + "\n")
        f.write(_cont_block_lines(cmin, cmax, cint, ncol, contours, fills,
                                  do_contours, do_colours, 0.0, 0.0, 1.0,
                                  0.0, 1, (0, 0, 0, 0, 0, 0),
                                  (0, 0, 0, 0, 0, 0), fills, 0))


def read_nprop_ascii(grid: Grid, path: str) -> str:
    """Read a ``.nprop.`` ascii file; return the name line."""
    with open(path) as f:
        name = f.readline().rstrip("\n")
        toks = []
        # values may wrap across lines; read until we have nn floats
        while len(toks) < grid.nn:
            line = f.readline()
            if not line:
                break
            toks.extend(line.split())
        grid.nprop = [float(t) for t in toks[:grid.nn]]
    return name


def save_nprop_binary(grid: Grid, path: str, name: str = "nprop") -> None:
    """Write a binary ``.nprop.`` file (save_nprp)."""
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    vals = grid.nprop
    cmin, cmax = min(vals), max(vals)
    cint = (cmax - cmin) / 16.0 if cmax > cmin else 1.0
    with open(path, "wb") as f:
        _wr_record(f, name.encode("ascii"))
        # Fortran nprop is declared plain ``real`` (default real, i.e.
        # real*4 / float32) - the binary file stores float32 values.
        _wr_record(f, _struct.pack("<" + "f" * grid.nn, *vals))
        _wr_record(f, _struct.pack("<" + "d" * 4, cmin, cmax, cint, 16))
        _wr_record(f, _struct.pack("<" + "?" * 2, True, False))
        _wr_record(f, _struct.pack("<" + "?" * 2, True, True))
        _wr_record(f, _struct.pack("<" + "d" * 4, 0.0, 0.0, 1.0, 0.0))
        _wr_record(f, _struct.pack("<i", 1))
        for _ in range(6):
            _wr_record(f, _struct.pack("<" + "d" * 4, 0.0, 0.0, 0.0, 0.0))
        _wr_record(f, _struct.pack("<" + "d" * 2, 0.0, 0.0))
        _wr_record(f, _struct.pack("<i", 1))
        _wr_record(f, _struct.pack("<i", 0))


def read_nprop_binary(grid: Grid, path: str) -> str:
    """Read a binary ``.nprop.`` file (read_nprp_file)."""
    with open(path, "rb") as f:
        name = _rd_record(f).decode("latin-1").rstrip(" \x00")
        arr = _struct.unpack("<" + "f" * grid.nn, _rd_record(f))
        grid.nprop = list(arr)
    return name


def save_eprop_ascii(grid: Grid, path: str, name: str = "eprop") -> None:
    """Write ``.eprop.`` ascii (save_eprp_file_ascii)."""
    vals = grid.eprop if grid.eprop else [0.0] * grid.ne
    cmin, cmax = min(vals), max(vals)
    cint = (cmax - cmin) / 16.0 if cmax > cmin else 1.0
    with open(path, "w") as f:
        f.write(name + "\n")
        f.write(" " + "  ".join(f"{v:.8g}" for v in vals) + "\n")
        f.write(_cont_block_lines(cmin, cmax, cint, 16, True, False,
                                  True, True, 0.0, 0.0, 1.0, 0.0, 1,
                                  (0, 0, 0, 0, 0, 0),
                                  (0, 0, 0, 0, 0, 0), 0, 0))


def read_eprop_ascii(grid: Grid, path: str) -> str:
    """Read a ``.eprop.`` ascii file; return the name line."""
    with open(path) as f:
        name = f.readline().rstrip("\n")
        toks = []
        while len(toks) < grid.ne:
            line = f.readline()
            if not line:
                break
            toks.extend(line.split())
        grid.eprop = [float(t) for t in toks[:grid.ne]]
    return name


def save_eprop_binary(grid: Grid, path: str, name: str = "eprop") -> None:
    """Write a binary ``.eprop.`` file (save_eprp)."""
    vals = grid.eprop if grid.eprop else [0.0] * grid.ne
    cmin, cmax = min(vals), max(vals)
    cint = (cmax - cmin) / 16.0 if cmax > cmin else 1.0
    with open(path, "wb") as f:
        _wr_record(f, name.encode("ascii"))
        # Fortran eprop is declared plain ``real`` (default real, i.e.
        # real*4 / float32) - the binary file stores float32 values.
        _wr_record(f, _struct.pack("<" + "f" * grid.ne, *vals))
        _wr_record(f, _struct.pack("<" + "d" * 4, cmin, cmax, cint, 16))
        _wr_record(f, _struct.pack("<" + "?" * 2, True, False))
        _wr_record(f, _struct.pack("<" + "?" * 2, True, True))
        _wr_record(f, _struct.pack("<" + "d" * 4, 0.0, 0.0, 1.0, 0.0))
        _wr_record(f, _struct.pack("<i", 1))
        for _ in range(6):
            _wr_record(f, _struct.pack("<" + "d" * 4, 0.0, 0.0, 0.0, 0.0))
        _wr_record(f, _struct.pack("<" + "d" * 2, 0.0, 0.0))
        _wr_record(f, _struct.pack("<i", 1))
        _wr_record(f, _struct.pack("<i", 0))


def read_eprop_binary(grid: Grid, path: str) -> str:
    """Read a binary ``.eprop.`` file (read_eprp_file)."""
    with open(path, "rb") as f:
        name = _rd_record(f).decode("latin-1").rstrip(" \x00")
        arr = _struct.unpack("<" + "f" * grid.ne, _rd_record(f))
        grid.eprop = list(arr)
    return name


# ----------------------------------------------------------------------
# chosen nodes
# ----------------------------------------------------------------------
def save_nch_ascii(grid: Grid, path: str, name: str = "chosen") -> None:
    """Write chosen-node ascii (save_nch_file_ascii): name line +
    one logical per node."""
    with open(path, "w") as f:
        f.write(name + "\n")
        f.write(" " + " ".join(
            "T" if grid.node_flag[i - 1] & (1 << CHOSEN) else "F"
            for i in range(1, grid.nn + 1)) + "\n")


def read_nch_ascii(grid: Grid, path: str, toggle: bool = False) -> str:
    """Read chosen-node ascii (read_nch_file_ascii)."""
    with open(path) as f:
        name = f.readline().rstrip("\n")
        toks = []
        while len(toks) < grid.nn:
            line = f.readline()
            if not line:
                break
            toks.extend(line.split())
    for i in range(min(grid.nn, len(toks))):
        on = toks[i].upper().startswith("T")
        bit = 1 << CHOSEN
        if toggle:
            if on:
                grid.node_flag[i] ^= bit
        else:
            grid.node_flag[i] &= ~bit
            if on:
                grid.node_flag[i] |= bit
    return name


def save_nch_binary(grid: Grid, path: str, name: str = "chosen") -> None:
    """Write chosen-node binary (save_n_chosen)."""
    with open(path, "wb") as f:
        _wr_record(f, name.encode("ascii"))
        _wr_record(f, _struct.pack(
            "<" + "?" * grid.nn,
            *[bool(grid.node_flag[i] & (1 << CHOSEN))
              for i in range(grid.nn)]))


def read_nch_binary(grid: Grid, path: str, toggle: bool = False) -> str:
    """Read chosen-node binary (read_nch_file)."""
    with open(path, "rb") as f:
        name = _rd_record(f).decode("latin-1").rstrip(" \x00")
        arr = _struct.unpack("<" + "?" * grid.nn, _rd_record(f))
    bit = 1 << CHOSEN
    for i in range(grid.nn):
        if toggle:
            if arr[i]:
                grid.node_flag[i] ^= bit
        else:
            grid.node_flag[i] &= ~bit
            if arr[i]:
                grid.node_flag[i] |= bit
    return name


# ----------------------------------------------------------------------
# chosen segments  (segs.f90 save_s_chosen / read_sch_file /
#                  save_sch_file_ascii / read_sch_file_ascii)
# ----------------------------------------------------------------------
def _seg_chosen(grid: Grid) -> List[bool]:
    """Per-segment chosen flags aligned with ``grid.edge_segments()``.

    The Fortran stores the segment-chosen logical per segment in the
    ``seg_is`` array (one entry per ``calc_segs`` segment).  Python
    keeps that in ``grid.seg_flag``; when ``seg_flag`` is missing or
    shorter than the segment list the flags are all False.
    """
    segs = grid.edge_segments()
    if len(grid.seg_flag) == len(segs):
        return [bool(f & (1 << CHOSEN)) for f in grid.seg_flag]
    return [False] * len(segs)


def save_sch_ascii(grid: Grid, path: str, name: str = "chosen segments"
                   ) -> None:
    """Write chosen-segment ascii (``save_sch_file_ascii``, segs.f90).

    Layout::

        cur_sch_name
        (togon(i), i = 1, nseg)         one logical per segment

    The logicals are written Fortran list-directed, so they wrap across
    lines as needed (here one per line, which reads back identically).
    """
    with open(path, "w") as f:
        f.write(name + "\n")
        for on in _seg_chosen(grid):
            f.write(" T\n" if on else " F\n")


def read_sch_ascii(grid: Grid, path: str, toggle: bool = False) -> str:
    """Read chosen-segment ascii (``read_sch_file_ascii``, segs.f90).

    The first line is the chosen-segment set name; then one logical per
    segment follows (wrapped lines are joined).  Returns the name.

    With ``toggle=True`` the flags are XOR-ed into the current chosen
    set, otherwise they replace it.
    """
    segs = grid.edge_segments()
    nseg = len(segs)
    with open(path) as f:
        name = f.readline().rstrip("\n")
        toks = []
        while len(toks) < nseg:
            line = f.readline()
            if not line:
                break
            toks.extend(line.split())
    if len(grid.seg_flag) != nseg:
        grid.seg_flag = [0] * nseg
    bit = 1 << CHOSEN
    for i in range(min(nseg, len(toks))):
        on = toks[i].upper().startswith("T")
        if toggle:
            if on:
                grid.seg_flag[i] ^= bit
        else:
            grid.seg_flag[i] &= ~bit
            if on:
                grid.seg_flag[i] |= bit
    return name


def save_sch_binary(grid: Grid, path: str, name: str = "chosen segments"
                    ) -> None:
    """Write chosen-segment binary (``save_s_chosen``, segs.f90).

    Layout (recorded)::

        write(9) cur_sch_name
        write(9) (check(seg_is(i),chosen), i=1,nseg)

    The logicals are stored as one byte each (the Fortran default
    logical size; ``save_nch_binary`` uses the same packing).
    """
    flags = _seg_chosen(grid)
    with open(path, "wb") as f:
        _wr_record(f, name.encode("ascii"))
        _wr_record(f, _struct.pack("<" + "?" * len(flags), *flags))


def read_sch_binary(grid: Grid, path: str, toggle: bool = False) -> str:
    """Read chosen-segment binary (``read_sch_file``, segs.f90)."""
    nseg = len(grid.edge_segments())
    with open(path, "rb") as f:
        name = _rd_record(f).decode("latin-1").rstrip(" \x00")
        arr = _struct.unpack("<" + "?" * nseg, _rd_record(f))
    if len(grid.seg_flag) != nseg:
        grid.seg_flag = [0] * nseg
    bit = 1 << CHOSEN
    for i in range(nseg):
        if toggle:
            if arr[i]:
                grid.seg_flag[i] ^= bit
        else:
            grid.seg_flag[i] &= ~bit
            if arr[i]:
                grid.seg_flag[i] |= bit
    return name


# ----------------------------------------------------------------------
# GMS scalar (.scl)  (nd.f90 write_prop_2_gms / read_gms_scalar)
# ----------------------------------------------------------------------
def gms_scalar_path(prefix: str, name: str) -> str:
    """Return the `.scl` filename used by GRID BUILDER for a nprop
    export: ``<prefix>.nprop_to_gms_scalar.<name>.scl``."""
    return f"{prefix}.nprop_to_gms_scalar.{name}.scl"


def save_nprop_gms_scalar(grid: Grid, path: str, name: str = "nprop") -> None:
    """Write ``grid.nprop`` as a GMS scalar dataset (``.scl``).

    Mirrors ``write_prop_2_gms`` in nd.f90::

        DATASET
        OBJTYPE mesh2d
        BEGSCL
        ND    <nn>
        NAME <name>
        TS  0.0    .0000
        <e15.8 value per node>
        ENDDS
    """
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    vals = grid.nprop
    with open(path, "w") as f:
        f.write("DATASET\n")
        f.write("OBJTYPE mesh2d\n")
        f.write("BEGSCL\n")
        f.write(f"ND {grid.nn}\n")
        f.write(f"NAME {name}\n")
        f.write("TS  0.0    .0000\n")
        for v in vals:
            f.write(f"{v:15.8e}\n")
        f.write("ENDDS\n")


def read_gms_scalar(grid: Grid, path: str) -> str:
    """Read a GMS scalar (``.scl``) file into ``grid.nprop``.

    Mirrors ``read_gms_scalar`` in nd.f90: the first line must contain
    ``DATASET``; the count follows the first ``ND `` marker; the values
    are read from after the ``TS `` line.  Returns the dataset ``NAME``
    (empty string if absent).
    """
    with open(path) as f:
        lines = f.readlines()
    # first line must be DATASET or it is not a GMS ascii dataset
    if not lines or "DATASET" not in lines[0].upper():
        raise ValueError("This file is not in GMS ascii data format")
    # find the ND line and read the node count
    nnp = None
    for line in lines:
        pos = line.find("ND ")
        if pos != -1:
            nnp = int(line[pos + 2:].split()[0])
            break
    if nnp is None:
        raise ValueError("No ND line found in GMS scalar file")
    # find the TS line, then read nnp following values
    ts_idx = None
    for i, line in enumerate(lines):
        if "TS " in line:
            ts_idx = i
            break
    if ts_idx is None:
        raise ValueError("No TS line found in GMS scalar file")
    toks = []
    for line in lines[ts_idx + 1:]:
        toks.extend(line.split())
        if len(toks) >= nnp:
            break
    grid.nprop = [float(t) for t in toks[:nnp]]
    name = ""
    for line in lines:
        if line.startswith("NAME "):
            name = line[5:].strip()
            break
    return name


# ======================================================================
# node-elevation CSV (nd.f90 Elevation_from_node_list)
# ======================================================================
def elevation_from_node_list(grid: Grid, path: str, ncol: int = 0,
                             nrow: int = 0, dx: float = 0.0,
                             dy: float = 0.0) -> int:
    """Read a ``*.csv`` file of ``nodeID, BEDelevation`` pairs and set
    ``grid.nprop[nodeID-1] = BEDelevation`` for every ``nodeID > 0``.

    Mirrors ``Elevation_from_node_list`` in nd.f90: the first line of
    the file (a header) is skipped, then every following line is read
    as two numbers.  The extra ``ncol/nrow/dx/dy`` arguments are
    accepted for call-compatibility with the Fortran signature (not
    used by the grid form).

    Returns the number of node elevations applied.
    """
    count = 0
    with open(path) as f:
        next(f, None)                  # header line
        for line in f:
            line = line.strip()
            if not line:
                continue
            try:
                node_id = int(line.split()[0])
                elevation = float(line.split()[1])
            except (IndexError, ValueError):
                continue               # skip malformed rows
            if node_id > 0:
                if node_id > grid.nn:
                    continue            # Fortran would index out of range
                if not grid.nprop:
                    grid.nprop = [0.0] * grid.nn
                grid.nprop[node_id - 1] = elevation
                count += 1
    return count


# ======================================================================
# summary helper (used by the GUI)
# ======================================================================
def import_all(path: str) -> Grid:
    """Dispatch an import by extension."""

    base = path
    low = path.lower()
    if low.endswith(".imp"):
        return import_imp_file(path)
    if low.endswith(".2dm"):
        return import_gms_2D_mesh(path)
    if low.endswith(".grd.ascii"):
        return import_all_ascii(path[:-len(".grd.ascii")])
    return import_all_ascii(path)
