"""Reach files and HEC-RAS cross-section data (GRID BUILDER ``rivers.f90``).

Ports the stream/reach portions of the River menu:

- :func:`read_reach` / :func:`save_reach`  — ``<prefix>.reach.<name>``
  files: a title line then ``node reach_length`` rows.
- :func:`cseg_2_reach`  — build a reach list from connected segment
  nodes (``cseg_2_reach`` in rivers.f90).
- :func:`read_hec2_data` — parse a HEC-RAS ``.HEC2`` cross-section file
  into per-section station/elevation arrays (``read_hec2_data``).
- :func:`xs_elev` — interpolate the channel elevation at a distance
  along a cross-section (``xs_elev``).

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


def calc_gradient_vector(secs: Sequence[Hec2Section]) -> List[Tuple[float, float]]:
    """Return the per-section channel gradient vector (dx, dl) along the
    thalweg between consecutive sections (``calc_gradient_vector``).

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
