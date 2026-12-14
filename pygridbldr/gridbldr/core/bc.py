"""Boundary-condition support (GRID BUILDER ``bnd.f90``).

Grid values per node:

- ``bc_1``  1st-type (specified head / concentration/value)
- ``bc_2``  2nd-type (specified flux / gradient)
- ``bc_3``  3rd-type (Cauchy / leakage)

each with a flag bit (1, 2, 3) in ``node_flag``.

Provided:

- :func:`set_first` / :func:`set_second` / :func:`set_third` -- flag
  chosen nodes and assign the value
- :func:`clear_chosen_bc` -- restore chosen nodes to 2nd-type with
  zero flux
- :func:`save_bc` / :func:`load_bc` -- native binary ``.bc.`` files
- :func:`save_bc_ascii` / :func:`load_bc_ascii` -- the old ascii form
- :func:`export_bc` / :func:`load_export_bc` -- HydroGeoSphere-friendly
  text listing
- :func:`head_to_elev` / :func:`head_to_nprop` -- head == elevation /
  nodal-property conversions
- :func:`sfunc` -- stream-function boundary ``.SFC`` file
- :func:`ltg3` -- leakage-to-3rd-type ``.ltg3_bc.`` file
- :func:`flux_leaving` -- out-flow across 3rd-type segments
"""
from __future__ import annotations

import math
import struct as _struct
from typing import List, Optional, Sequence

from .grid import Grid
from .iofmt import (B_1ST_TYPE, B_2ND_TYPE, B_3RD_TYPE, CHOSEN,
                    _rd_record, _wr_record)

# ----------------------------------------------------------------------
# selection helpers
# ----------------------------------------------------------------------
def _check(grid: Grid, node: int, bit: int) -> bool:
    return bool(grid.node_flag[node - 1] & (1 << bit))


def _set(grid: Grid, node: int, bit: int) -> None:
    grid.node_flag[node - 1] |= (1 << bit)


def _clear(grid: Grid, node: int, bit: int) -> None:
    grid.node_flag[node - 1] &= ~(1 << bit)


def bc_nodes(grid: Grid, btype: int) -> List[int]:
    """1-based node numbers flagged with the given bc type (1/2/3)."""
    return [i for i in range(1, grid.nn + 1) if _check(grid, i, btype)]


def bc_values(grid: Grid, btype: int) -> List[tuple]:
    """``(node, value)`` pairs for the given bc type."""
    arr = {1: grid.bc_1, 2: grid.bc_2, 3: grid.bc_3}[btype]
    return [(i, arr[i - 1]) for i in bc_nodes(grid, btype)]


# ----------------------------------------------------------------------
# setting / clearing
# ----------------------------------------------------------------------
def set_first(grid: Grid, chosen: Sequence[int], value) -> None:
    """Set the chosen nodes to 1st-type ``bc_1 = value``.

    ``value`` may be a single float or a sequence with one entry per
    node.
    """
    if isinstance(value, (int, float)):
        vals = [float(value)] * len(chosen)
    else:
        vals = [float(v) for v in value]
    for n, v in zip(chosen, vals):
        _set(grid, n, B_1ST_TYPE)
        _clear(grid, n, B_2ND_TYPE)
        _clear(grid, n, B_3RD_TYPE)
        grid.bc_1[n - 1] = v


def set_second(grid: Grid, chosen: Sequence[int], value) -> None:
    """Set the chosen nodes to 2nd-type ``bc_2 = value`` (flux)."""
    if isinstance(value, (int, float)):
        vals = [float(value)] * len(chosen)
    else:
        vals = [float(v) for v in value]
    for n, v in zip(chosen, vals):
        _clear(grid, n, B_1ST_TYPE)
        _set(grid, n, B_2ND_TYPE)
        _clear(grid, n, B_3RD_TYPE)
        grid.bc_2[n - 1] = v


def set_third(grid: Grid, chosen: Sequence[int], value) -> None:
    """Set the chosen nodes to 3rd-type ``bc_3 = value`` (leakage)."""
    if isinstance(value, (int, float)):
        vals = [float(value)] * len(chosen)
    else:
        vals = [float(v) for v in value]
    for n, v in zip(chosen, vals):
        _clear(grid, n, B_1ST_TYPE)
        _clear(grid, n, B_2ND_TYPE)
        _set(grid, n, B_3RD_TYPE)
        grid.bc_3[n - 1] = v


def clear_chosen_bc(grid: Grid, chosen: Optional[Sequence[int]] = None) -> None:
    """Set the chosen nodes back to 2nd-type with all values zero.

    Mirrors ``clear_chosen_bc`` in bnd.f90: 1st/3rd bits cleared, 2nd
    bit set, all three bc arrays zeroed.  With ``chosen=None`` every
    node (i.e. all those with the CHOSEN bit) is cleared.
    """
    if chosen is None:
        chosen = [i for i in range(1, grid.nn + 1)
                  if _check(grid, i, CHOSEN)]
    for n in chosen:
        _clear(grid, n, B_1ST_TYPE)
        _set(grid, n, B_2ND_TYPE)
        _clear(grid, n, B_3RD_TYPE)
        grid.bc_1[n - 1] = 0.0
        grid.bc_2[n - 1] = 0.0
        grid.bc_3[n - 1] = 0.0


# ----------------------------------------------------------------------
# native binary .bc.  (sequential unformatted: name + int flags +
# real*4 triples)
# ----------------------------------------------------------------------
def save_bc(grid: Grid, path: str, name: str = "Boundary conditions"
            ) -> None:
    """Save the current bc to a native GRID BUILDER ``.bc.`` file.

    Format (save_bnd in bnd.f90): one record holding the 80-char
    condition name, then one int32 record per node carrying the *type
    flag* node value (the same int that lives in ``node_flag``),
    finally one record of ``3 x nn`` real*4 values (bc_1, bc_2, bc_3
    node by node).
    """
    with open(path, "wb") as f:
        _wr_record(f, name.encode("ascii") or b" " * 80)
        for i in range(grid.nn):
            _wr_record(f, _struct.pack("<i",
                        grid.node_flag[i] if i < len(grid.node_flag) else 0))
        _wr_record(f, _struct.pack(
            "<" + "f" * (3 * grid.nn),
            *[v for t in zip(
                (grid.bc_1 if len(grid.bc_1) == grid.nn else [0.0] * grid.nn),
                (grid.bc_2 if len(grid.bc_2) == grid.nn else [0.0] * grid.nn),
                (grid.bc_3 if len(grid.bc_3) == grid.nn else [0.0] * grid.nn))
              for v in t]))


def load_bc(grid: Grid, path: str, name: Optional[str] = None) -> str:
    """Read a native ``.bc.`` file into the grid's node flags/values.

    Unlike the Fortran ``read_bnd_file`` (which re-uses its own
    ``node()`` values), here the record contents are used directly:
    the per-node record is the node flag integer for that node (the
    program wrote ``node(i)`` at write time, which is exactly the
    current ``node_flag`` value), and the final record is the three bc
    value arrays.

    Returns the condition name read from the file.
    """
    with open(path, "rb") as f:
        raw = _rd_record(f)
        if name is None:
            name = raw.decode("latin-1").rstrip(" \x00")
        for i in range(grid.nn):
            n = _struct.unpack("<i", _rd_record(f))[0]
            if i < len(grid.node_flag):
                grid.node_flag[i] = n
        arr = _struct.unpack("<" + "f" * (3 * grid.nn), _rd_record(f))
        for i in range(grid.nn):
            grid.bc_1[i] = arr[3 * i]
            grid.bc_2[i] = arr[3 * i + 1]
            grid.bc_3[i] = arr[3 * i + 2]
    return name


# ----------------------------------------------------------------------
# ascii .bc.  (save_bnd_file_ascii)
# ----------------------------------------------------------------------
def save_bc_ascii(grid: Grid, path: str, name: str = "Boundary conditions"
                  ) -> None:
    """Write the bc to an ascii file: name line, one ``node_flag`` per
    line, then ``bc_1 bc_2 bc_3`` triples (``save_bnd_file_ascii``)."""
    with open(path, "w") as f:
        f.write(name + "\n")
        for i in range(grid.nn):
            f.write(f"{grid.node_flag[i]}\n")
        for i in range(grid.nn):
            f.write(f" {grid.bc_1[i]:.8g} {grid.bc_2[i]:.8g} "
                    f"{grid.bc_3[i]:.8g}\n")


def load_bc_ascii(grid: Grid, path: str) -> str:
    """Read an ascii bc file (``read_bnd_file_ascii``)."""
    with open(path) as f:
        name = f.readline().rstrip("\n")
        for i in range(grid.nn):
            grid.node_flag[i] = int(f.readline().split()[0])
        for i in range(grid.nn):
            toks = f.readline().split()
            grid.bc_1[i], grid.bc_2[i], grid.bc_3[i] = \
                (float(t) for t in toks[:3])
    return name


# ----------------------------------------------------------------------
# export conditions (HydroGeoSphere input style)
# ----------------------------------------------------------------------
def export_bc(grid: Grid, path: str, name: str = "Boundary conditions"
              ) -> None:
    """Write the three bc sections for HGS ("export_bnd" in bnd.f90):

    1. count of 1st-type nodes + ``node value`` lines
    2. count of non-zero 2nd-type nodes + ``node value`` lines
    3. count of 3rd-type nodes + ``node value`` lines
    """
    ncon = len(bc_nodes(grid, B_1ST_TYPE))
    nflx = sum(1 for i in bc_nodes(grid, B_2ND_TYPE)
               if abs(grid.bc_2[i - 1]) > 1.0e-37)
    nthrd = len(bc_nodes(grid, B_3RD_TYPE))
    with open(path, "w") as f:
        f.write(name + "\n")
        f.write(f" {ncon}  first-type nodes \n")
        for i in bc_nodes(grid, B_1ST_TYPE):
            f.write(f" {i} {grid.bc_1[i-1]:.8g}\n")
        f.write(f" {nflx} non-zero second-type nodes\n")
        for i in bc_nodes(grid, B_2ND_TYPE):
            if abs(grid.bc_2[i - 1]) > 1.0e-37:
                f.write(f" {i} {grid.bc_2[i-1]:.8g}\n")
        f.write(f" {nthrd}  third-type nodes \n")
        for i in bc_nodes(grid, B_3RD_TYPE):
            f.write(f" {i} {grid.bc_3[i-1]:.8g}\n")


def load_export_bc(grid: Grid, path: str) -> str:
    """Parse a ``.bc_exported.`` file produced by :func:`export_bc`
    (or by the Fortran ``export_bnd``) and apply it to the grid.

    Returns the condition name line.
    """
    with open(path) as f:
        name = f.readline().rstrip("\n")
        while True:
            line = f.readline()
            if not line:
                break
            line = line.strip()
            if not line:
                continue
            toks = line.split()
            n = int(toks[0])
            what = " ".join(toks[1:])
            targets = []
            for _ in range(n):
                t = f.readline().split()
                if len(t) < 2:
                    break
                targets.append((int(t[0]), float(t[1])))
            if "first" in what:
                for i, v in targets:
                    set_first(grid, [i], v)
            elif "second" in what:
                for i, v in targets:
                    set_second(grid, [i], v)
            elif "third" in what:
                for i, v in targets:
                    set_third(grid, [i], v)
    return name


# ----------------------------------------------------------------------
# Xtras: head conversions, sfunc, ltg3, flux
# ----------------------------------------------------------------------
def head_to_elev(grid: Grid, chosen: Optional[Sequence[int]] = None) -> None:
    """Set 1st-type head equal to the node elevation y
    (``head_eq_elev``)."""
    if chosen is None:
        chosen = [i for i in range(1, grid.nn + 1) if _check(grid, i, CHOSEN)]
    set_first(grid, chosen, [grid.y[i - 1] for i in chosen])


def head_to_nprop(grid: Grid, chosen: Optional[Sequence[int]] = None) -> None:
    """Set 1st-type head equal to the nodal property (``head_eq_func``)."""
    if chosen is None:
        chosen = [i for i in range(1, grid.nn + 1) if _check(grid, i, CHOSEN)]
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
    vals = [grid.nprop[i - 1] for i in chosen]
    set_first(grid, chosen, vals)


def sfunc(grid: Grid, path: str, name: str = "Boundary conditions") -> None:
    """Write the stream-function boundary file ``.flow2d_stream_bc.``.

    Port of ``save_sfunc`` (bnd.f90): first-type nodes on the outer
    boundary whose upstream AND downstream neighbours are also 1st-type
    become "second-type sf" with value ``(bc_1(nds)-bc_1(nus))/2``;
    every other outer-boundary node becomes "first-type sf" with value
    ``bc_2``.
    """
    if not grid.obn:
        raise ValueError("sfunc requires an outer boundary")
    obn = grid.obn[1:]
    n = len(obn)
    n1 = n2 = 0
    klass = []
    for i in range(n):
        nus = obn[(i - 1) % n]
        nds = obn[(i + 1) % n]
        if _check(grid, nus, B_1ST_TYPE) and _check(grid, nds, B_1ST_TYPE):
            n2 += 1
            klass.append("second")
        else:
            n1 += 1
            klass.append("first")
    with open(path, "w") as f:
        f.write("Stream function boundary\n")
        f.write(f"{n1}  first-type sf\n")
        for i in range(n):
            if klass[i] == "first":
                f.write(f" {obn[i]} {grid.bc_2[obn[i]-1]:.8g}\n")
        f.write(f"{n2}  second-type sf\n")
        for i in range(n):
            if klass[i] == "second":
                nus = obn[(i - 1) % n]
                nds = obn[(i + 1) % n]
                val = (grid.bc_1[nds - 1] - grid.bc_1[nus - 1]) / 2.0
                f.write(f" {obn[i]} {val:.8g}\n")


def find_bel(grid: Grid, n1: int, n2: int) -> int:
    """Return the element number containing edge (n1, n2)."""
    for i, (a, b, c) in enumerate(grid.in_, start=1):
        if (a == n1 and (b == n2 or c == n2)) or \
           (b == n1 and (a == n2 or c == n2)) or \
           (c == n1 and (a == n2 or b == n2)):
            return i
    return 0


def _direct(xv, yv, x1, y1, x2, y2) -> bool:
    """True if the vector (x1,y1)->(xv,yv) points into (towards) the
    segment n1-n2; port of ``direct`` (used with ``entering`` semantics
    by the Fortran)."""
    # sign of cross product of (n2-n1) x (xv - n1)
    return (x2 - x1) * (yv - y1) - (y2 - y1) * (xv - x1) > 0.0


def _vnorm(grid, nel, n1, n2, entering) -> float:
    xv = grid.x[n1 - 1] + (grid.eprop[nel - 1]
                           if nel and nel <= len(grid.eprop) else 1.0)
    yv = grid.y[n1 - 1] + 1.0
    if entering:
        if abs(grid.x[n2 - 1] - grid.x[n1 - 1]) > 0.0:
            a = (grid.y[n2 - 1] - grid.y[n1 - 1]) / \
                (grid.x[n2 - 1] - grid.x[n1 - 1])
            b = -1.0
            c = grid.y[n1 - 1] - a * grid.x[n1 - 1]
            return abs((a * xv + b * yv + c) / math.sqrt(a * a + b * b))
        return 1.0
    return 0.0


def ltg3(grid: Grid, path: str,
         name: str = "Boundary conditions") -> None:
    """Write ``.ltg3_bc.``: 3rd-type segments on the outer boundary with
    positive outward normal velocity and their ``bc_3`` value."""
    if not grid.obn:
        raise ValueError("ltg3 requires an outer boundary")
    obn = grid.obn[1:]
    n = len(obn)
    rows = []
    for i in range(n):
        n1 = obn[i]
        n2 = obn[(i + 1) % n]
        if _check(grid, n1, B_3RD_TYPE) and _check(grid, n2, B_3RD_TYPE):
            nel = find_bel(grid, n1, n2)
            vnorm = _vnorm(grid, nel, n1, n2, True)
            if vnorm > 0.0:
                rows.append((nel, n1, n2, vnorm, grid.bc_3[n1 - 1]))
    with open(path, "w") as f:
        f.write(f"{len(rows)}\n")
        for nel, n1, n2, vnorm, b3 in rows:
            f.write(f" {nel} {n1} {n2} {vnorm:.8g} {b3:.8g}\n")


def flux_leaving(grid: Grid, path: str,
                 name: str = "Boundary conditions") -> float:
    """Write ``.flux_leaving.`` for every 3rd-type segment whose outward
    normal component is positive; return the total flux.

    Port of ``flux_leaving`` (bnd.f90): over every area boundary
    segment, if both end nodes are 3rd-type and the element-velocity
    component leaving the domain is positive, the flux is
    ``vnorm * length``.
    """
    rows = []
    total = 0.0
    for j in range(1, grid.area + 1):
        bn = grid.bn[j - 1]
        seq = bn[:-1] if bn and bn[0] == bn[-1] else bn[:]
        for i in range(len(seq)):
            n1 = seq[i]
            n2 = seq[(i + 1) % len(seq)]
            if _check(grid, n1, B_3RD_TYPE) and _check(grid, n2, B_3RD_TYPE):
                nel = find_bel(grid, n1, n2)
                vnorm = _vnorm(grid, nel, n1, n2, True)
                if vnorm > 0.0:
                    dist = math.hypot(grid.x[n1 - 1] - grid.x[n2 - 1],
                                      grid.y[n1 - 1] - grid.y[n2 - 1])
                    flux = vnorm * dist
                    rows.append((nel, n1, n2, vnorm, dist, flux))
                    total += flux
    with open(path, "w") as f:
        f.write(f"{len(rows)}\n")
        f.write("Element       Node1         Node2          Vnorm     "
                "Length        Flux\n")
        for nel, n1, n2, vnorm, dist, flux in rows:
            f.write(f" {nel:9d} {n1:9d} {n2:9d} {vnorm:18.5g} "
                    f"{dist:18.5g} {flux:18.5g}\n")
        f.write(f" sumflux {total:.8g}\n")
    return total
