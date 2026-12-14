"""Mesh data model for pygridbldr.

Mirrors the central arrays of the Fortran ``gb`` module:

    x, y          node coordinates (1-based index in Fortran,
                  hence list index 0 == Fortran node 1)
    in            element connectivity (ne, 3) 1-based node numbers
    el_area       element -> area number (1-based)
    bn[a]         node list of area boundary a (list of 1-based node #s)
    obn           outer boundary node list (1-based)
    nbn[a]        len(bn[a])
    hole[a]       True if area a is a hole (not filled)
    elength[a]     target edge length in area a
    stretch[a]    stretching factor in area a
    ndrop[a]      node-drop rate in area a
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import List

from . import geometry


class GridGenerationError(RuntimeError):
    """Raised when mesh generation fails."""


@dataclass
class AreaProperties:
    """Mesh-generation parameters for one area."""
    elength: float = 200.0        # target element length (x)
    y_elength: float = 200.0      # target element length (y)  (cross-sections)
    stretch_factor: float = 2.0   # grading / stretching factor
    ndrop_rate: int = 1           # node drop rate
    hole: bool = False            # True => do not fill with elements


class Grid:
    """Finite-element mesh data."""

    def __init__(self, plan_view: bool = True):
        self.plan_view = plan_view
        self.title = ["", "", ""]
        # nodes -------------------------------------------------------
        self.x: List[float] = []
        self.y: List[float] = []
        self.node_flag: List[int] = []
        self.bc_1: List[float] = []
        self.bc_2: List[float] = []
        self.bc_3: List[float] = []
        # elements ----------------------------------------------------
        self.in_: List[List[int]] = []     # connectivity, 1-based
        self.el_area: List[int] = []
        self.nprop: List[float] = []       # node property (e.g. elevation)
        self.eprop: List[float] = []       # element property
        # boundary ----------------------------------------------------
        self.obn: List[int] = []           # outer boundary nodes (1-based)
        self.bn: List[List[int]] = []      # per-area boundary nodes
        self.hole: List[bool] = []
        self.elength: List[float] = []
        self.y_elength: List[float] = []
        self.stretch_factor: List[float] = []
        self.ndrop_rate: List[int] = []
        self.plot_area: List[bool] = []
        self.bs: List[List[int]] = []      # per-area: list of segment numbers
        # element / segment flags (from .gbc)
        self.elem_flag: List[int] = []     # element flags (1-based)
        self.seg_flag: List[int] = []      # segment flags (seg_is)

    # ------------------------------------------------------------------
    # basic queries
    # ------------------------------------------------------------------
    @property
    def nn(self) -> int:
        return len(self.x)

    @property
    def ne(self) -> int:
        return len(self.in_)

    @property
    def area(self) -> int:
        return len(self.bn)

    @property
    def xmin(self) -> float:
        return min(self.x) if self.x else 0.0

    @property
    def xmax(self) -> float:
        return max(self.x) if self.x else 0.0

    @property
    def ymin(self) -> float:
        return min(self.y) if self.y else 0.0

    @property
    def ymax(self) -> float:
        return max(self.y) if self.y else 0.0

    # ------------------------------------------------------------------
    # construction helpers
    # ------------------------------------------------------------------
    def add_node(self, x: float, y: float,
                 flag: int = 0, bc1: float = 0.0,
                 bc2: float = 0.0, bc3: float = 0.0) -> int:
        """Append a node, return its 1-based node number."""
        self.x.append(float(x))
        self.y.append(float(y))
        self.node_flag.append(int(flag))
        self.bc_1.append(float(bc1))
        self.bc_2.append(float(bc2))
        self.bc_3.append(float(bc3))
        return len(self.x)

    def add_element(self, n1: int, n2: int, n3: int, area: int = 1) -> int:
        """Append a triangle (1-based node numbers), return element #."""
        self.in_.append([int(n1), int(n2), int(n3)])
        self.el_area.append(int(area))
        self.eprop.append(0.0)
        return len(self.in_)

    def nprop_at(self, inode: int) -> float:
        """Node property value (used by the GMS/2DM writer)."""
        if not self.nprop:
            return 0.0
        return self.nprop[inode - 1]

    # ------------------------------------------------------------------
    # outer / area boundary management
    # ------------------------------------------------------------------
    def _sync_flags(self) -> None:
        """Mark nodes that lie on the outer boundary (out_bndy=10) or any
        boundary (any_bndy=11) so the .gbc flag array is populated (used
        by the original GRID BUILDER for boundary-condition selection)."""
        on_set = set(self.obn) if self.obn else set()
        any_set = set()
        for bn in self.bn:
            any_set |= set(bn)
        for i in range(self.nn):
            f = self.node_flag[i]
            if (i + 1) in on_set:
                f |= (1 << 10)   # out_bndy
            if (i + 1) in any_set:
                f |= (1 << 11)   # any_bndy
            self.node_flag[i] = f

    def set_outer_boundary(self, node_list) -> None:
        """Set the outer boundary from a list of 1-based node numbers."""
        self.obn = [0] + [int(n) for n in node_list]
        # mirfor the Fortran convention bn(area, 0)=nn (wrap-around)
        self.obn[0] = self.obn[-1]

    def set_area_boundary(self, area: int, node_list) -> None:
        """Set the node list of ``area`` (1-based) from a node-number list.

        ``node_list`` may repeat the first node as the last; the stored
        list keeps bn[a][0] == bn[a][-1] convention.
        """
        while len(self.bn) < area:
            self.bn.append([])
            self.hole.append(False)
            self.elength.append(200.0)
            self.y_elength.append(200.0)
            self.stretch_factor.append(2.0)
            self.ndrop_rate.append(1)
            self.plot_area.append(True)
        lst = [int(n) for n in node_list]
        if lst[0] != lst[-1]:
            lst = lst + [lst[0]]
        self.bn[area - 1] = lst
        self.hole[area - 1] = False

    def set_area_props(self, area: int, p: AreaProperties) -> None:
        while len(self.bn) < area:
            self.set_area_boundary(len(self.bn) + 1, [1, 1])
        i = area - 1
        self.elength[i] = p.elength
        self.y_elength[i] = p.y_elength
        self.stretch_factor[i] = p.stretch_factor
        self.ndrop_rate[i] = p.ndrop_rate
        self.hole[i] = p.hole

    # ------------------------------------------------------------------
    # boundary helpers used by the generators
    # ------------------------------------------------------------------
    def area_polygon(self, area: int):
        """Return (px, py) vertex lists for area (closed)."""
        bn = self.bn[area - 1]
        # Fortran bn(area,0)==nbn => wrap; bn list already has wrap in [0]
        px = [self.x[n - 1] for n in bn]
        py = [self.y[n - 1] for n in bn]
        return px, py

    def outer_polygon(self):
        return self.area_polygon(1)   # area 1 is the outer boundary

    def in_area(self, area: int, px: float, py: float) -> bool:
        px_, py_ = self.area_polygon(area)
        return geometry.point_in_polygon(px, py, px_, py_)

    def in_ob(self, px: float, py: float) -> bool:
        """True if (px,py) is inside the outer boundary (obn).

        Port of Fortran ``in_ob`` (pnpoly.f90), which crosses-counts
        over the *outer* boundary node list -- not over area 1.  This
        matters in multi-area grids where area 1 does not contain the
        whole domain.

        ``obn`` follows the wrap convention (obn[0] == obn[-1], like
        Fortran's obn(0:onbn)) so it is a closed polygon already.
        """
        seq = self.obn
        if len(seq) < 4:            # closed list needs >= 4 entries
            return False
        px_ = [self.x[n - 1] for n in seq]
        py_ = [self.y[n - 1] for n in seq]
        return geometry.point_in_polygon(px, py, px_, py_)

    # ------------------------------------------------------------------
    # segments (from calc_segments in cuts.f90)
    # ------------------------------------------------------------------
    def calc_segments(self):
        """Return list of segments: (n1, n2, area1, area2).

        n1/n2 are 1-based upstream/downstream node numbers for area1.
        area2 == 0 for outer-boundary-only segments.
        """
        segs = []          # [n1, n2, a1, a2]
        for k in range(1, self.area + 1):
            bn = self.bn[k - 1]
            for i in range(len(bn) - 1):
                if bn[i] == 0 or bn[i + 1] == 0:
                    raise GridGenerationError(
                        "A node with incidence zero arose while "
                        "calculating segments")
                n1, n2 = bn[i], bn[i + 1]
                placed = False
                for j, s in enumerate(segs):
                    if n1 == s[1] and n2 == s[0]:
                        segs[j][3] = k
                        placed = True
                        break
                if not placed:
                    segs.append([n1, n2, k, 0])
        return segs

    def edge_segments(self):
        """Return every unique edge of the triangulation.

        Mirrors the Fortran ``calc_segs`` + ``new_segment``: for each
        node i (1..nn) each connected node j > i yields one segment.

        Each entry: ``[n1, n2, el1, el2]`` where n1/n2 are the 1-based
        node numbers (n1 < n2) and el1/el2 the element numbers sharing
        the edge (el2 == 0 for a boundary edge).

        The count equals ``nn + ne - 1`` for a connected planar
        triangulation (Euler's formula: triangles contribute 3ne edge
        incidences; an interior edge joins 2 triangles, a boundary edge
        1, so nseg = (3ne + nb)/2 = nn + ne - 1).
        """
        if getattr(self, "_edge_segs", None) is not None:
            return self._edge_segs
        edge_el = {}          # (min,max) -> list of element numbers
        for k, (a, b, c) in enumerate(self.in_, start=1):
            for x, y in ((a, b), (b, c), (c, a)):
                if x == y:
                    continue
                key = (min(x, y), max(x, y))
                edge_el.setdefault(key, []).append(k)
        segs = []
        for (n1, n2), els in sorted(edge_el.items()):
            segs.append([n1, n2, els[0], els[1] if len(els) > 1 else 0])
        self._edge_segs = segs
        return segs

    def area_segments(self):
        """Return the area-boundary segments (same as ``calc_segments``)."""
        return self.calc_segments()

    # ------------------------------------------------------------------
    # derived stats
    # ------------------------------------------------------------------
    def stats(self) -> dict:
        return {
            "nn": self.nn,
            "ne": self.ne,
            "area": self.area,
            "xmin": self.xmin, "xmax": self.xmax,
            "ymin": self.ymin, "ymax": self.ymax,
            "nseg": len(self.calc_segments()),
            "nobn": (len(self.obn) - 1) if self.obn else 0,
        }

    def bounds(self):
        return (self.xmin, self.xmax, self.ymin, self.ymax)
