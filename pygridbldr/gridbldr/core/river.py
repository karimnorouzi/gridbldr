"""Reach files and HEC-RAS cross-section data (GRID BUILDER ``rivers.f90``).

Ports the stream/reach portions of the River menu:

- :func:`read_reach` / :func:`save_reach`  — ``<prefix>.reach.<name>``
  files: a title line then ``node reach_length`` rows.
- :func:`cseg_2_reach`  — build a reach list from connected segment
  nodes (``cseg_2_reach`` in rivers.f90).
- :func:`read_hec2_data` — parse a HEC-RAS ``.HEC2`` cross-section file
  into per-section station/elevation arrays (``read_hec2_data``).
- :func:`calc_gradient_vector` — per-element gradient from the nodal
  property ``nprop`` into ``(evx, evy)`` (``calc_gradient_vector``).
- :func:`section_gradient_vectors` — per-section thalweg gradient
  (station shift, reach length) between consecutive sections.
- :func:`hec2_to_reach` — project HEC2 sections onto a digitised
  reach polyline (``hec2_to_reach``), returning (left, centre, right)
  points per section.
- :func:`pt_on_line` — cross-product side test (``pt_on_line``).
- :func:`hec2_elevations` — assign the grid node property (bed
  elevation) by interpolating the HEC2 sections along the reach
  (``hec2_elevations``).

The reach file format::

    <reach name>
    <node1> <reach length 1>
    <node2> <reach length 2>
    ...
"""
from __future__ import annotations

import math
from typing import Dict, List, Optional, Sequence, Tuple

from .grid import Grid


# ======================================================================
# reach files
# ======================================================================
def read_reach(path: str) -> Tuple[str, List[Tuple[int, float]]]:
    """Read a ``.reach.<name>`` file.

    Returns ``(name, [(node, length), ...])``.  The Fortran routine
    reads pairs of reals; the node number is taken as the integer part.
    """
    name = ""
    rows: List[Tuple[int, float]] = []
    with open(path) as f:
        name = f.readline().rstrip("\n")
        for line in f:
            toks = line.replace(",", " ").split()
            if len(toks) < 2:
                continue
            try:
                rows.append((int(float(toks[0])), float(toks[1])))
            except ValueError:
                continue
    return name, rows


def save_reach(path: str, name: str,
               rows: Sequence[Tuple[int, float]]) -> None:
    """Write a ``.reach.<name>`` file."""
    with open(path, "w") as f:
        f.write(name + "\n")
        for node, length in rows:
            f.write(f"  {node}  {length:.15g}\n")


# ======================================================================
# cseg -> reach (build a reach from connected segments)
# ======================================================================
def cseg_2_reach(segments: Sequence[Tuple[int, int]],
                 start: Optional[int] = None) -> List[int]:
    """Assemble a contiguous node chain from unordered segments.

    Port of ``cseg_2_reach`` (rivers.f90): given a list of unordered
    segments ``(n1, n2)`` (the area-boundary segments of a digitised
    stream), return the ordered node list forming one continuous chain,
    starting from ``start`` (a node of the chain) or the first segment's
    endpoint with the fewest connections.

    The chain is open (the Fortran routine builds rchlist(1..nnrch)).
    """
    adj: Dict[int, List[int]] = {}
    for a, b in segments:
        adj.setdefault(a, []).append(b)
        adj.setdefault(b, []).append(a)
    # pick start = endpoint of degree 1 if available, else any node
    ends = [n for n, nb in adj.items() if len(nb) == 1]
    start = start or (ends[0] if ends else next(iter(adj)))
    chain = [start]
    prev = 0
    cur = start
    while True:
        nxt_list = [n for n in adj.get(cur, []) if n != prev]
        if not nxt_list:
            break
        nxt = nxt_list[0]
        chain.append(nxt)
        prev, cur = cur, nxt
        if len(chain) > len(adj):       # cycle guard
            break
    return chain


# ======================================================================
# HEC-RAS .HEC2 cross-sections
# ======================================================================
class Hec2Section:
    """One HEC-RAS cross-section.

    ``station`` / ``elev`` are parallel lists (the ``GR`` rows).
    ``secno`` is the section number, ``stchl`` / ``stchr`` the left /
    right station limits, ``xlch`` the channel length to the next
    section.
    """

    def __init__(self, secno: int = 0):
        self.secno = secno
        self.station: List[float] = []
        self.elev: List[float] = []
        self.stchl = 0.0
        self.stchr = 0.0
        self.xlch = 0.0

    @property
    def nstations(self) -> int:
        return len(self.station)

    def min_elev(self) -> float:
        if not self.elev:
            return 0.0
        return min(self.elev)

    def thalweg(self) -> Tuple[float, float]:
        """(station, elevation) of the lowest point."""
        if not self.station:
            return (0.0, 0.0)
        i = min(range(len(self.elev)), key=self.elev.__getitem__)
        return (self.station[i], self.elev[i])


def read_hec2_data(path: str) -> List[Hec2Section]:
    """Parse a HEC-RAS ``.HEC2`` file into a list of sections.

    Only cross-sections defined by an ``X1`` line are read (repeat
    sections, ``numst == 0``, are skipped) and their ``GR`` station /
    elevation rows collected, exactly as ``read_hec2_data`` does.
    """
    sections: List[Hec2Section] = []
    cur: Optional[Hec2Section] = None
    with open(path, errors="replace") as f:
        for raw in f:
            line = raw.rstrip("\n")
            if len(line) >= 2 and line[:2].upper() == "X1":
                toks = line[2:].split()
                try:
                    secno = int(float(toks[0]))
                    numst = int(float(toks[1]))
                except (ValueError, IndexError):
                    continue
                if numst == 0:
                    cur = None
                    continue
                sec = Hec2Section(secno)
                if len(toks) >= 3:
                    sec.stchl = float(toks[2])
                if len(toks) >= 4:
                    sec.stchr = float(toks[3])
                if len(toks) >= 6:
                    sec.xlch = float(toks[5])
                sections.append(sec)
                cur = sec
                continue
            if cur is not None and len(line) >= 2 and \
                    line[:2].upper() == "GR":
                vals = line[2:].replace(",", " ").split()
                try:
                    vals = [float(v) for v in vals]
                except ValueError:
                    continue
                # GR rows alternate elev,station pairs
                for i in range(0, len(vals) - 1, 2):
                    cur.elev.append(vals[i])
                    cur.station.append(vals[i + 1])
    return sections


def xs_elev(sec: Hec2Section, dist: float) -> float:
    """Interpolate the bed elevation at ``dist`` along a section.

    Port of ``xs_elev`` (rivers.f90): linear interpolation in station
    between the nearest pair of sampled stations; clamps at the ends.
    """
    if not sec.station:
        return 0.0
    if dist <= sec.station[0]:
        return sec.elev[0]
    if dist >= sec.station[-1]:
        return sec.elev[-1]
    for i in range(len(sec.station) - 1):
        s0, s1 = sec.station[i], sec.station[i + 1]
        if s0 <= dist <= s1:
            t = (dist - s0) / (s1 - s0) if s1 != s0 else 0.0
            return sec.elev[i] + t * (sec.elev[i + 1] - sec.elev[i])
    return sec.elev[-1]


def calc_gradient_vector(grid: Grid) -> List[Tuple[float, float]]:
    """Calculate gradient vectors from ``nprop`` (elevation).

    Direct port of ``calc_gradient_vector`` (rivers.f90).  For every
    element the three corner ``(x, y)`` coordinates are used to build
    the basis ``bb``/``c`` and the gradient of the nodal property over
    the element is computed as

        vx = -(bb1*nprop(a)+bb2*nprop(b)+bb3*nprop(c)) / dl
        vy = -(c1*nprop(a)+c2*nprop(b)+c3*nprop(c))   / dl

    (identical in form to ``vector.calc_velocity`` but without the
    hydraulic-conductivity / porosity scaling).  Returns the ``ne``
    ``(vx, vy)`` tuples -- the ``evx`` / ``evy`` arrays.
    """
    if not grid.nprop:
        grid.nprop = [0.0] * grid.nn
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
        h1 = grid.nprop[a - 1]
        h2 = grid.nprop[b - 1]
        h3 = grid.nprop[c - 1]
        vx = -(bb1 * h1 + bb2 * h2 + bb3 * h3) / dl
        vy = -(cc1 * h1 + cc2 * h2 + cc3 * h3) / dl
        out.append((vx, vy))
    return out


def section_gradient_vectors(secs: Sequence[Hec2Section]
                             ) -> List[Tuple[float, float]]:
    """Return the per-section channel gradient vector (dx, dl) along the
    thalweg between consecutive sections.

    Returns the (``dx``, ``dl``) pairs where ``dx`` is the station shift
    and ``dl`` the reach length between section ``i`` and ``i+1``.
    """
    out: List[Tuple[float, float]] = []
    for i in range(len(secs) - 1):
        sx, _ = secs[i].thalweg()
        sxn, _ = secs[i + 1].thalweg()
        dx = sxn - sx
        dl = secs[i].xlch if secs[i].xlch else math.hypot(
            sx, sxn)
        out.append((dx, dl))
    return out


# ======================================================================
# projections of HEC2 sections onto a digitised reach
# ======================================================================
def order_nodes(nel: int, n1: int, n2: int, in_: Sequence[Sequence[int]]
                ) -> Tuple[int, int]:
    """Order nodes ``n1`` and ``n2`` of element ``nel`` according to the
    element's local numbering (``order_nodes``, rivers.f90:622).

    ``in_`` is the element connectivity table (``grid.in_``).  The two
    node numbers are swapped so that the pair follows the cyclic local
    order 1-2-3: if the local positions of (n1, n2) are (2,1), (3,2) or
    (1,3) the nodes are reversed.  Returns the ordered ``(n1, n2)``.
    """
    in1 = in2 = 0
    for i in range(3):
        if in_[nel - 1][i] == n1:
            in1 = i + 1
        if in_[nel - 1][i] == n2:
            in2 = i + 1
    if (in1 == 2 and in2 == 1) or (in1 == 3 and in2 == 2) or \
            (in1 == 1 and in2 == 3):
        return n2, n1
    return n1, n2


def hec2_to_reach(
    secs: Sequence[Hec2Section],
    reach_nodes: Sequence[Tuple[float, float]],
    reach_lengths: Optional[Sequence[float]] = None,
) -> List[Tuple[Tuple[float, float], Tuple[float, float],
                Tuple[float, float]]]:
    """Project HEC2 cross-sections onto a reach polyline.

    Port of ``hec2_to_reach`` (rivers.f90).  The reach is given by
    ``reach_nodes`` (the outfall-first ordered node coordinates) and the
    cumulative reach length at each node, ``reach_lengths`` (optional --
    derived by summing segment lengths if omitted).

    The total HEC2 length (``sum(xlch)``) is scaled to the reach length
    by the adjustment factor ``rch_fac`` so each section is placed along
    the reach at the scaled cumulative station.  Returns one entry per
    section: ``((xl, yl), (xc, yc), (xr, yr))`` -- left-bank, channel
    centre (on the reach) and right-bank points.  The section's bank
    limits ``stchl`` / ``stchr`` (and thalweg ``xs(i,1)``) are measured
    as distances from the left bank toward the right.
    """
    if not secs:
        return []
    reach = list(reach_nodes)
    if reach_lengths is None:
        reach_lengths = []
        acc = 0.0
        for (x1, y1), (x2, y2) in zip(reach, reach[1:]):
            acc += math.hypot(x2 - x1, y2 - y1)
            reach_lengths.append(acc)
        reach_lengths = [0.0] + reach_lengths if reach_lengths else [0.0]

    rl = list(reach_lengths)
    if len(rl) < len(reach):
        rl = rl + [rl[-1]] * (len(reach) - len(rl))
    total_rch = rl[-1]

    sum_xlch = sum(s.xlch for s in secs)
    rch_fac = total_rch / sum_xlch if sum_xlch > 0.0 else 1.0

    out: List[Tuple[Tuple[float, float], Tuple[float, float],
                    Tuple[float, float]]] = []
    wsum = 0.0
    for sec in secs:
        wsum += sec.xlch * rch_fac
        placed = False
        for j in range(len(reach) - 1):
            x1, y1 = reach[j]
            x2, y2 = reach[j + 1]
            if rl[j] <= wsum < rl[j + 1]:
                denom = rl[j + 1] - rl[j]
                rmu = ((wsum - rl[j]) / denom) if denom != 0.0 else 0.0
                xc = (1.0 - rmu) * x1 + rmu * x2
                yc = (1.0 - rmu) * y1 + rmu * y2
                dx = x2 - x1
                dy = y2 - y1
                dl = math.hypot(dx, dy)
                ch_mp = (sec.stchl + sec.stchr) / 2.0
                # thalweg station of this section (xs(i,1))
                th_x = sec.station[0] if sec.station else ch_mp
                dl_ratio = (ch_mp - th_x) / dl if dl != 0.0 else 0.0
                xl = xc + dy * dl_ratio
                yl = yc - dx * dl_ratio
                ch_end = (sec.station[-1] - ch_mp) if sec.station else 0.0
                dr_ratio = ch_end / dl if dl != 0.0 else 0.0
                xr = xc - dy * dr_ratio
                yr = yc + dx * dr_ratio
                out.append(((xl, yl), (xc, yc), (xr, yr)))
                placed = True
                break
        if not placed:
            # beyond the last reach node: clamp to the final segment end
            xc, yc = reach[-1]
            out.append(((xc, yc), (xc, yc), (xc, yc)))
    return out


def pt_on_line(xpt: float, ypt: float,
               x1: float, y1: float, x2: float, y2: float) -> float:
    """Cross-product side test (``pt_on_line`` in rivers.f90).

    Returns 0 when ``(xpt, ypt)`` lies on the line through ``(x1, y1)``
    and ``(x2, y2)``; the sign distinguishes the two half planes.
    """
    return (ypt - y1) * (x2 - x1) - (xpt - x1) * (y2 - y1)


def hec2_elevations(
    grid: Grid,
    secs: Sequence[Hec2Section],
    xsg: Sequence[Tuple[Tuple[float, float], Tuple[float, float],
                        Tuple[float, float]]],
    reach_nodes: Sequence[Tuple[float, float]],
    reach_lengths: Optional[Sequence[float]] = None,
) -> None:
    """Assign node property ``nprop`` = interpolated bed elevation.

    Port of ``hec2_elevations`` (rivers.f90).  For every grid node the
    nearest reach node is found; the two cross-sections bracketing that
    reach node determine a linear interpolation parameter ``rmu`` and the
    node is projected onto the line from its reach node towards the next
    reach node (``pt_on_line`` side test).  The elevation is read from
    the bracketing cross-sections at the projected station and blended by
    ``rmu``.

    ``xsg`` comes from :func:`hec2_to_reach` (one ``((xl,yl),(xc,yc),
    (xr,yr))`` triple per section).  Nodes are skipped when they lie
    farther from the reach than the projected bank distance (the Fortran
    code only colours nodes close enough to the section).
    """
    if not secs or len(xsg) != len(secs):
        return
    nxsec = len(secs)
    reach = list(reach_nodes)
    if reach_lengths is None:
        reach_lengths = []
        acc = 0.0
        for (x1, y1), (x2, y2) in zip(reach, reach[1:]):
            acc += math.hypot(x2 - x1, y2 - y1)
            reach_lengths.append(acc)
        reach_lengths = [0.0] + reach_lengths if reach_lengths else [0.0]
    rl = list(reach_lengths)
    if len(rl) < len(reach):
        rl = rl + [rl[-1]] * (len(reach) - len(rl))

    sum_xlch = sum(s.xlch for s in secs)
    rch_fac = (rl[-1] / sum_xlch) if sum_xlch > 0.0 else 1.0

    small = 1.0e-3
    nnrch = len(reach)
    # cumulative scaled section distances
    wsum_sec: List[float] = [0.0]
    for s in secs:
        wsum_sec.append(wsum_sec[-1] + s.xlch * rch_fac)

    if len(grid.nprop) < grid.nn:
        grid.nprop = [0.0] * grid.nn
    nn_old = len(grid.nprop)
    if nn_old < grid.nn:
        grid.nprop.extend([0.0] * (grid.nn - nn_old))

    for i in range(grid.nn):
        xi = grid.x[i]
        yi = grid.y[i]
        # nearest reach node
        dist_min = 1e20
        n_rch = 0
        for j in range(nnrch):
            xr0, yr0 = reach[j]
            dist = math.hypot(xi - xr0, yi - yr0)
            if dist < dist_min:
                dist_min = dist
                n_rch = j
        # search bracketing sections
        for k in range(nxsec - 1):
            w0 = wsum_sec[k]
            w1 = wsum_sec[k + 1]
            if w0 - small <= rl[n_rch] <= w1 + small:
                denom = w1 - w0
                rmu = ((rl[n_rch] - w0) / denom) if denom != 0.0 else 0.0
                # upstream / downstream reach nodes around this section
                xc, yc = reach[n_rch]
                if n_rch < nnrch - 1:
                    xn2, yn2 = reach[n_rch + 1]
                    f = pt_on_line(xi, yi, xc, yc, xn2, yn2)
                else:
                    xn2, yn2 = reach[n_rch - 1]
                    f = pt_on_line(xi, yi, xn2, yn2, xc, yc)
                # bank half-widths from the two sections
                dl_mp = (secs[k].stchl + secs[k].stchr) / 2.0 \
                    - (secs[k].station[0] if secs[k].station else 0.0)
                dl_mp_next = (secs[k + 1].stchl + secs[k + 1].stchr) / 2.0 \
                    - (secs[k + 1].station[0]
                       if secs[k + 1].station else 0.0)
                dl_mp_nr = (1.0 - rmu) * dl_mp + rmu * dl_mp_next
                if f <= 0.0:                      # left bank
                    if dist_min < dl_mp_nr and dl_mp_nr > 0.0:
                        base_l = (secs[k].station[0]
                                  if secs[k].station else 0.0)
                        base_r = (secs[k + 1].station[0]
                                  if secs[k + 1].station else 0.0)
                        dpointl = base_l + (1.0 - dist_min / dl_mp_nr) * dl_mp
                        dpointr = base_r + \
                            (1.0 - dist_min / dl_mp_nr) * dl_mp_next
                        elevu = xs_elev(secs[k], dpointl)
                        elevd = xs_elev(secs[k + 1], dpointr)
                        grid.nprop[i] = (1.0 - rmu) * elevu + rmu * elevd
                else:                              # right bank
                    ch_mp = (secs[k].stchl + secs[k].stchr) / 2.0
                    dr_end = (secs[k].station[-1] - ch_mp
                              if secs[k].station else 0.0)
                    ch_mp_next = (secs[k + 1].stchl + secs[k + 1].stchr) / 2.0
                    dr_end_next = (secs[k + 1].station[-1] - ch_mp_next
                                   if secs[k + 1].station else 0.0)
                    dr_end_nr = (1.0 - rmu) * dr_end + rmu * dr_end_next
                    if dist_min < dr_end_nr:
                        dpointl = ch_mp + dist_min
                        elevu = xs_elev(secs[k], dpointl)
                        dpointr = ch_mp_next + dist_min
                        elevd = xs_elev(secs[k + 1], dpointr)
                        grid.nprop[i] = (1.0 - rmu) * elevu + rmu * elevd
                break
