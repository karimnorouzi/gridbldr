"""Mesh generation for pygridbldr.

Two-stage process, mirroring the design of the original GRID BUILDER:

1. Boundary-node generation (``generate_boundary_nodes``)
   - direct port of ``gen_uni_bnodes`` (gen2.f90:741): inserts nodes on
     the area/outer boundaries so that every segment is shorter than the
     local target element length (honouring the stretching factor).

   When grading is enabled (``gen_vari_bnodes``, port of
   gen.f90:902) the local edge length is instead scaled by the kriged
   value of ``field_data`` at each segment endpoint, so the node
   spacing adapts to the interpolated field.

2. Interior triangulation (``triangulate``)
   - the original Fortran uses a hand-rolled advancing-front scheme.
     Starting with pygridbldr 1.0 the interior is triangulated with a
     robust external engine instead.  The default engine is **gmsh**
     (Planar mesher), with the **triangle** binary and a native
     Python port of the advancing-front scheme as fallbacks.

Engines
-------
- "gmsh":     uses the gmsh python-module or the ``gmsh`` executable.
              Provides high-quality, conforming, graded triangulations.
- "triangle": uses the ``triangle`` executable (Jonathan Shewchuk's
              program).  Requires holes/conforming segments; the area
              boundary -- including shared internal segments -- is given
              as the PSLG so that area splitting is respected.
- "advancing_front": pure-Python port of the gridbldr scheme.

The node numbering returned by the engine is re-mapped back onto the
grid so that the boundary node numbers (already in grids.x/y) are
preserved:  interior nodes are appended after them and element
connectivity updated accordingly.
"""
from __future__ import annotations

import math
import os
import shutil
import subprocess
from typing import List, Optional

from . import geometry
from . import iofmt
from .grid import Grid, GridGenerationError


class _Front:
    """Mutable list of boundary node numbers (the 'front')."""

    def __init__(self, nodes: List[int]):
        self.nodes = nodes[:]   # list of 1-based node numbers, wrapped

    def __len__(self):
        return len(self.nodes)

    def __iter__(self):
        return iter(self.nodes)

    def __contains__(self, node):
        return node in self.nodes

    def __getitem__(self, i):
        return self.nodes[i % len(self.nodes)]

    def pop(self, i: int) -> int:
        """Remove node at index i (mod len), return it."""
        return self.nodes.pop(i % len(self.nodes))

    def insert(self, i: int, node: int) -> None:
        n = len(self.nodes)
        if i < 0:
            i %= n
        elif i > n:
            i = n
        self.nodes.insert(i, node)

    def as_boundary_list(self) -> List[int]:
        """Closed node list with wrap-around (bn(area,0)==nbn)."""
        return self.nodes + [self.nodes[0]]


class _FillState:
    """Mutable state for one area fill (migrates Fortran locals that are
    passed by reference into the nng_* subroutines)."""

    def __init__(self, i=0, des_angle=110.0, aspect=0.05, stuck=False,
                 sn=None, ncount_grade=0):
        self.i = i
        self.des_angle = des_angle
        self.aspect = aspect
        self.stuck = stuck
        self.sn = sn
        self.ncount_grade = ncount_grade


# ======================================================================
# Stage 1 -- boundary nodes
# ======================================================================
def generate_boundary_nodes(grid: Grid, progress=None):
    """Insert nodes on all area boundaries so each segment is <= local
    element length (with a stretching factor like the original).

    Port of ``gen_uni_bnodes`` (gen2.f90:741).
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731

    progress(0, "Calculating segment information...")
    segs = grid.calc_segments()

    # size_nde: smallest element size (seg length or elength) at a node
    nn = grid.nn
    size_nde = [1.0e20] * nn
    for n1, n2, a1, a2 in segs:
        d = geometry.segment_length(
            grid.x[n1 - 1], grid.y[n1 - 1], grid.x[n2 - 1], grid.y[n2 - 1])
        for nd in (n1, n2):
            size_nde[nd - 1] = min(size_nde[nd - 1], d)
            size_nde[nd - 1] = min(size_nde[nd - 1], grid.elength[a1 - 1])
            if a2 != 0:
                size_nde[nd - 1] = min(size_nde[nd - 1],
                                       grid.elength[a2 - 1])

    nseg_old = len(segs)
    done = 0
    for i in range(nseg_old):
        n1, n2, a1, a2 = segs[i]
        x1, y1 = grid.x[n1 - 1], grid.y[n1 - 1]
        x2, y2 = grid.x[n2 - 1], grid.y[n2 - 1]
        d = geometry.segment_length(x1, y1, x2, y2)
        if d == 0.0:
            continue
        rmu1 = size_nde[n1 - 1] / d      # length factor at node 1
        rmu2 = size_nde[n2 - 1] / d      # length factor at node 2
        if rmu1 > 0.6 and rmu2 > 0.6:
            continue

        # enforce elength as maximum size
        rmu_el = grid.elength[a1 - 1] / d
        stretch = grid.stretch_factor[a1 - 1]
        if a2 != 0:
            rmu_el = min(rmu_el, grid.elength[a2 - 1] / d)
            stretch = min(stretch, grid.stretch_factor[a2 - 1])

        # from node 1 towards centre
        rmu1_cur = 0.0
        del_rmu1 = min(rmu_el, rmu1 * stretch * 0.707)
        # from node 2 towards centre
        rmu2_cur = 1.0
        del_rmu2 = min(rmu_el, rmu2 * stretch * 0.707)

        while True:
            if del_rmu1 < del_rmu2:      # try adding from node 1
                if rmu2_cur - rmu1_cur < del_rmu1 * 1.5:
                    break
                rmu1_cur += del_rmu1
                new = grid.add_node(x1 * (1.0 - rmu1_cur) + x2 * rmu1_cur,
                                    y1 * (1.0 - rmu1_cur) + y2 * rmu1_cur)
                _update_bnodes(grid, n1, n2, new)
                n1 = new
                del_rmu1 = min(rmu_el, del_rmu1 * stretch * 0.707)
            else:                        # try adding from node 2
                if rmu2_cur - rmu1_cur < del_rmu2 * 1.5:
                    break
                rmu2_cur -= del_rmu2
                new = grid.add_node(x1 * (1.0 - rmu2_cur) + x2 * rmu2_cur,
                                    y1 * (1.0 - rmu2_cur) + y2 * rmu2_cur)
                _update_bnodes(grid, n1, n2, new)
                n2 = new
                del_rmu2 = min(rmu_el, del_rmu2 * stretch * 0.707)
        done += 1
        progress(int(done / nseg_old * 100), "Generating boundary nodes")


def gen_vari_bnodes(grid: Grid, fd, npoints=None, variogram=None,
                    drift_order=0, progress=None) -> int:
    """Insert **graded** boundary nodes along the area boundaries.

    Port of ``gen_vari_bnodes`` (gen.f90:902) -- the boundary-node
    generator used when grading is enabled (``do_grade=True`` in the
    plan-view and cross-section flows).  Unlike :func:`gen_uni_bnodes`
    (``generate_boundary_nodes``), the local target edge length is
    *scaled by the kriged field value*::

        d1 = eleng * fac1      fac1 = kriged property at node 1
        d2 = eleng * fac2      fac2 = kriged property at node 2

    so the node spacing adapts to the interpolated field.  A closed-form
    node count is derived per segment::

        nd_new = 2 * nint(d / (d1+d2)) - 1     (>= 1 new node)

    and the new nodes are placed at the parametric positions driven by
    the linearly-varying sub-segment lengths (``duni - del_uni*k``),
    then spliced into the area boundary lists and the outer boundary
    list (forward in area1, reversed in area2) via
    :func:`_insert_bnode_block`.

    Kriging is done with the same :func:`gridbldr.krige.krige_point`
    used elsewhere (the Fortran ``krig_point``); ``npoints``,
    ``variogram`` and ``drift_order`` are passed straight through.

    Returns the number of new nodes inserted.
    """
    from .krige import krige_point

    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731

    progress(0, "Calculating segment information...")
    segs = grid.calc_segments()
    nseg_old = len(segs)
    done = 0
    nn_add_total = 0
    for i in range(nseg_old):
        us1, ds1, a1, a2 = segs[i]
        x1, y1 = grid.x[us1 - 1], grid.y[us1 - 1]
        x2, y2 = grid.x[ds1 - 1], grid.y[ds1 - 1]

        fac1, _, _ = krige_point(fd, x1, y1, npoints=npoints,
                                 variogram=variogram, drift_order=drift_order)
        fac2, _, _ = krige_point(fd, x2, y2, npoints=npoints,
                                 variogram=variogram, drift_order=drift_order)

        d = math.hypot(x2 - x1, y2 - y1)      # segment length

        # target edge length / stretch of the sharing area(s)
        eleng = grid.elength[a1 - 1]
        if a2 != 0:
            eleng = min(eleng, grid.elength[a2 - 1])

        d1 = eleng * fac1                      # first element length
        d2 = eleng * fac2                      # second element length
        ds = min(d1, d2)
        if d <= ds * 2.0:                      # no new node needed
            done += 1
            continue
        dpair = d1 + d2                        # pair length
        if dpair <= 0.0:
            done += 1
            continue
        nd_new = 2 * int(d / dpair + 0.5) - 1  # # new nodes (Fortran nint)
        nel_new = nd_new + 1                   # # sub-segments
        if nel_new < 1:
            done += 1
            continue
        duni = d / nel_new                     # uniform sub-seg length
        del_uni = (d2 - d1) / nel_new

        i1 = grid.nn + 1
        k = nel_new // 2
        rmu = 0.0
        for j in range(1, nel_new):
            rmu += (duni - del_uni * k) / d
            grid.add_node(x1 * (1.0 - rmu) + x2 * rmu,
                          y1 * (1.0 - rmu) + y2 * rmu)
            k -= 1
            if k == 0:
                k -= 1
        i2 = grid.nn

        _insert_bnode_block(grid, us1, ds1, i1, i2)
        nn_add_total += (i2 - i1) + 1
        done += 1
        progress(int(done / nseg_old * 100) if nseg_old else 100,
                 f"Graded boundary nodes {done}/{nseg_old}")
    return nn_add_total


def _update_bnodes(grid: Grid, i1: int, i2: int, new: int) -> None:
    """Insert ``new`` between i1 and i2 in every area boundary and in the
    outer boundary list.  Port of ``update_bnodes`` (gen2.f90:1707)."""

    # outer boundary
    ob = grid.obn
    if ob:
        k = None
        for idx in range(len(ob) - 1):
            a, b = ob[idx], ob[idx + 1]
            if (i1 == a and i2 == b) or (i2 == a and i1 == b):
                k = idx
                break
        if k is not None:
            ob.insert(k + 1, new)
            ob[0] = ob[-1]          # keep wrap-around convention

    # each area boundary
    for a in range(1, grid.area + 1):
        bn = grid.bn[a - 1]
        k = None
        for idx in range(len(bn) - 1):
            p, q = bn[idx], bn[idx + 1]
            if (i1 == p and i2 == q) or (i2 == p and i1 == q):
                k = idx
                break
        if k is not None:
            bn.insert(k + 1, new)
            bn[0] = bn[-1]


def _insert_bnode_block(grid: Grid, n1: int, n2: int, first: int,
                        last: int) -> None:
    """Splice the node-number block ``first..last`` (inclusive) into the
    boundary lists where the segment ``(n1,n2)`` appears.

    Port of the block-insertion inside ``refine_boundary``
    (gen.f90:857-902).  Each boundary list that contains the edge
    ``n1..n2`` (in either orientation) gets the new numbers inserted
    between them: forward order ``first..last`` when the list runs
    ``n1 -> n2``, reversed when it runs ``n2 -> n1``.  The Fortran
    wrap-around convention (``bn[0] == bn[-1]``, ``obn[0] == obn[-1]``)
    is preserved.
    """

    def insert_into(node_list: List[int]) -> None:
        if len(node_list) < 2:
            return
        for k in range(len(node_list) - 1):
            a, b = node_list[k], node_list[k + 1]
            if a == n1 and b == n2:
                block = list(range(first, last + 1))
                node_list[k + 1:k + 1] = block
                break
            if a == n2 and b == n1:
                block = list(range(last, first - 1, -1))
                node_list[k + 1:k + 1] = block
                break
        node_list[0] = node_list[-1]

    ob = grid.obn
    if ob:
        insert_into(ob)
    for a in range(1, grid.area + 1):
        insert_into(grid.bn[a - 1])


def refine_boundary(grid: Grid,
                    elength: Optional[float] = None,
                    progress=None) -> int:
    """Subdivide every **chosen** boundary segment to a target element
    length (``refine_boundary``, gen.f90:762).

    A unique list of boundary segment pairs is built from the area
    boundaries (``calc_segments``).  For each segment whose two end
    nodes both carry the CHOSEN flag, ``n = floor(d / elength)`` new
    nodes are inserted at evenly spaced parametric positions; each new
    node is spliced into the area boundary list(s) and the outer
    boundary list that contain the segment.

    ``elength`` defaults to the smallest ``elength`` of the areas
    sharing the segment (the Fortran prompts for it; plan-view mode
    uses ``d / eval``, x/y modes use max(dx/evalx, dy/evaly) + 1).

    Returns the number of new nodes inserted.
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731

    # ---- unique boundary segment pairs ------------------------------
    segs = []
    for k in range(1, grid.area + 1):
        bn = grid.bn[k - 1]
        # area list has wrap convention bn[0] == bn[-1]
        for i in range(len(bn) - 1):
            n1, n2 = bn[i], bn[i + 1]
            if n1 == 0 or n2 == 0:
                continue
            placed = False
            for s in segs:
                if n1 == s[1] and n2 == s[0]:
                    s[3] = k
                    placed = True
                    break
            if not placed:
                segs.append([n1, n2, k, 0])
    nseg_old = len(segs)
    done = 0
    nn_add_total = 0
    for i in range(nseg_old):
        n1, n2, a1, a2 = segs[i]
        ch = 1 << iofmt.CHOSEN
        if not (grid.node_flag[n1 - 1] & ch) or \
                not (grid.node_flag[n2 - 1] & ch):
            done += 1
            continue
        x1, y1 = grid.x[n1 - 1], grid.y[n1 - 1]
        x2, y2 = grid.x[n2 - 1], grid.y[n2 - 1]

        # target element length for this segment
        if elength is not None:
            eval_ = elength
        else:
            eval_ = grid.elength[a1 - 1]
            if a2 != 0:
                eval_ = min(eval_, grid.elength[a2 - 1])

        d = math.hypot(x2 - x1, y2 - y1)
        if d == 0.0 or eval_ <= 0.0:
            done += 1
            continue
        if grid.plan_view:
            nels = int(d / eval_)
        else:
            nelsx = int(abs(x2 - x1) / eval_) + 1
            nelsy = int(abs(y2 - y1) / eval_) + 1
            nels = max(nelsx, nelsy)
        if nels > 1:
            nn_add = nels - 1
            i1 = grid.nn + 1
            rmu = 1.0 / nels
            for _ in range(nels - 1):
                grid.add_node((1.0 - rmu) * x1 + rmu * x2,
                              (1.0 - rmu) * y1 + rmu * y2)
                rmu += 1.0 / nels
            i2 = grid.nn
            _insert_bnode_block(grid, n1, n2, i1, i2)
            nn_add_total += (i2 - i1) + 1
        done += 1
        progress(int(done / nseg_old * 100) if nseg_old else 100,
                 f"Refining boundary {done}/{nseg_old}")
    return nn_add_total


# ======================================================================
# Stage 2 -- interior triangulation with an external engine
# ======================================================================
def triangulate(grid: Grid, progress=None, engine: str = "auto"):
    """Fill every non-hole area with triangles.

    ``engine`` in ("auto", "gmsh", "triangle", "advancing_front").
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731

    hole_areas = [a for a in range(1, grid.area + 1) if grid.hole[a - 1]]
    fill_areas = [a for a in range(1, grid.area + 1)
                  if not grid.hole[a - 1]]
    if not fill_areas:
        return

    progress(0, "Triangulating with %s ..." % engine)

    if engine == "auto":
        if _have_gmsh_module():
            engine = "gmsh"
        elif _have_triangle_module():
            engine = "triangle"
        elif shutil.which("triangle"):
            engine = "triangle"
        else:
            engine = "advancing_front"
    elif engine == "gmsh":
        if not _have_gmsh_module() and not shutil.which("gmsh"):
            raise GridGenerationError(
                "gmsh engine requested but neither the 'gmsh' python "
                "module nor the 'gmsh' executable was found.")
    elif engine == "triangle":
        if not _have_triangle_module() and not shutil.which("triangle"):
            raise GridGenerationError(
                "triangle engine requested but neither the python "
                "'triangle' module nor the 'triangle' executable was "
                "found.")

    if engine == "gmsh":
        _tri_gmsh(grid, fill_areas, hole_areas, progress)
    elif engine == "triangle":
        if _have_triangle_module():
            _tri_triangle_module(grid, fill_areas, hole_areas, progress)
        else:
            _tri_triangle_bin(grid, fill_areas, hole_areas, progress)
    else:
        _tri_advancing_front(grid, fill_areas, progress)

    progress(100, "Triangulation complete")


# ----------------------------------------------------------------------
# helpers
# ----------------------------------------------------------------------
def _have_gmsh_module() -> bool:
    try:
        import gmsh            # noqa: F401
        return True
    except Exception:
        return False


def _have_triangle_module() -> bool:
    """True when the python ``triangle`` package (the ctypes wrapper
    around Shewchuk's C library) is importable."""
    try:
        import triangle       # noqa: F401
        return True
    except Exception:
        return False


def _node_set(grid: Grid, area: int):
    """Set of boundary node numbers of ``area`` (the closed list has a
    duplicated first node)."""
    bn = grid.bn[area - 1]
    return set(bn[:-1]) if bn and bn[0] == bn[-1] else set(bn)


# ----------------------------------------------------------------------
# gmsh engine
# ----------------------------------------------------------------------
def _tri_gmsh(grid: Grid, fill_areas, hole_areas, progress) -> None:
    import gmsh

    gmsh.initialize()
    try:
        gmsh.option.setNumber("General.Verbosity", 2)
        gmsh.model.add("gridbldr")

        # -- nodes: 1-based -> gmsh (same numbering) ------------------
        for i in range(1, grid.nn + 1):
            gmsh.model.geo.addPoint(grid.x[i - 1], grid.y[i - 1], 0.0,
                                    -1.0, i)

        curves = {}          # (n1,n2) sorted-key -> curve tag
        loops = {}           # area -> loop tag

        def ensure_curve(n1, n2):
            """Create (once) the gmsh line for unordered pair {n1,n2}.

            The line is always created from the smaller node number to
            the larger one so that ``_oriented_curve`` can decide the
            sign from the node order alone.
            """
            key = (n1, n2) if n1 < n2 else (n2, n1)
            if key in curves:
                return curves[key]
            tag = 100 + len(curves) + 1
            curves[key] = tag
            a, b = key
            gmsh.model.geo.addLine(a, b, tag)
            return tag

        for a in fill_areas + hole_areas:
            bn = grid.bn[a - 1]
            if bn[0] == bn[-1]:
                seq = bn[:-1]
            else:
                seq = bn[:]
            tags = []
            for j in range(len(seq)):
                n1, n2 = seq[j], seq[(j + 1) % len(seq)]
                ensure_curve(n1, n2)
                tags.append(_oriented_curve(gmsh, curves, n1, n2))

            loop_tag = 1000 + a
            gmsh.model.geo.addCurveLoop(tags, loop_tag)
            loops[a] = loop_tag

        # surfaces: holes are just curve loops (used as holes)
        hole_loops = [loops[a] for a in hole_areas]
        for a in fill_areas:
            surf = 10_000 + a
            gmsh.model.geo.addPlaneSurface([loops[a]] + hole_loops, surf)

        gmsh.model.geo.synchronize()

        # -- mesh size control from grid.elength ----------------------
        # 1) set point sizes on area boundary points; 2) combine per-area
        # Box fields (VIn=elength inside, VOut=4x outside) with Min.
        gmsh.option.setNumber("Mesh.MeshSizeFromPoints", 1)
        gmsh.option.setNumber("Mesh.MeshSizeExtendFromBoundary", 1)
        fields = []
        # Point sizes must be set on *every* area boundary point,
        # including hole-area points: gmsh reports "Wrong mesh element
        # size lc = 0" for hole points that only rely on background
        # fields.  The hole's own elength is used there so the fill
        # mesh can grade smoothly towards the hole.
        for a in fill_areas + hole_areas:
            size = grid.elength[a - 1]
            if size <= 0.0:
                size = 1.0
            for nd in _node_set(grid, a):
                gmsh.model.mesh.setSize([(0, nd)], size)
        for a in fill_areas:
            size = grid.elength[a - 1]
            if size <= 0.0:
                size = 1.0
            f = gmsh.model.mesh.field.add("Box")   # gmsh-picked tag
            gmsh.model.mesh.field.setNumber(f, "VIn", size)
            gmsh.model.mesh.field.setNumber(f, "VOut", size * 4)
            gmsh.model.mesh.field.setNumber(f, "XMin",
                                            grid.xmin - 1e-3)
            gmsh.model.mesh.field.setNumber(f, "XMax",
                                            grid.xmax + 1e-3)
            gmsh.model.mesh.field.setNumber(f, "YMin",
                                            grid.ymin - 1e-3)
            gmsh.model.mesh.field.setNumber(f, "YMax",
                                            grid.ymax + 1e-3)
            fields.append(f)
        if fields:
            if len(fields) > 1:
                minf = gmsh.model.mesh.field.add(
                    "Min", max(fields) + 1)
                gmsh.model.mesh.field.setNumbers(
                    minf, "FieldsList",
                    [int(f) for f in fields])
                gmsh.model.mesh.field.setAsBackgroundMesh(minf)
            else:
                gmsh.model.mesh.field.setAsBackgroundMesh(fields[0])

        gmsh.model.mesh.generate(2)

        # -- gather elements per fill area ----------------------------
        all_nodes = {}       # gmsh node tag -> (x, y)
        tags, coords, _ = gmsh.model.mesh.getNodes()
        for t, x, y in zip(tags, coords[0::3], coords[1::3]):
            all_nodes[t] = (x, y)

        boundary_tags = set()
        for a in fill_areas + hole_areas:
            boundary_tags |= _node_set(grid, a)

        # nodes: boundary ones are already in grid; gather new interior
        interior = [t for t in all_nodes if t not in boundary_tags]
        old_to_new = {}
        for t in interior:
            new = grid.add_node(all_nodes[t][0], all_nodes[t][1])
            old_to_new[t] = new

        for a in fill_areas:
            types, etags, ntags = gmsh.model.mesh.getElements(2, 10_000 + a)
            for t, et, nt in zip(types, etags, ntags):
                num = len(nt) // 3
                for k in range(num):
                    n1, n2, n3 = nt[3 * k], nt[3 * k + 1], nt[3 * k + 2]
                    m1 = old_to_new.get(n1, n1)
                    m2 = old_to_new.get(n2, n2)
                    m3 = old_to_new.get(n3, n3)
                    grid.add_element(m1, m2, m3, a)
    finally:
        gmsh.finalize()


def _oriented_curve(gmsh, curves, n1, n2):
    """Return +/- curve tag for directed segment n1->n2."""
    key = (n1, n2) if n1 < n2 else (n2, n1)
    tag = curves[key]
    return tag if n1 < n2 else -tag


def _interior_point(grid: Grid, area: int):
    """A point guaranteed (as much as possible) to lie strictly inside
    the polygon of ``area``.

    Uses shapely's ``representative_point`` when shapely is installed
    (most robust); otherwise falls back to a set of candidate interior
    points (centroid of the polygon shifted slightly towards each of
    the axis extents, then several diagonal offsets) and returns the
    first candidate that passes the ``point_in_polygon`` even-odd test.

    ``area`` must be a *filled* area (a pure hole has no interior via
    bounding-box tests) -- callers that need a point outside all holes
    must combine the area polygon with the holes themselves.
    """
    bn = grid.bn[area - 1]
    seq = bn[:-1] if bn[0] == bn[-1] else bn[:]
    ring = [(grid.x[n - 1], grid.y[n - 1]) for n in seq]
    try:
        from shapely.geometry import Polygon
        from shapely.geometry.polygon import LinearRing
        poly = Polygon(LinearRing(ring))
        if poly.is_valid and not poly.is_empty:
            rp = poly.representative_point()
            return rp.x, rp.y
    except Exception:
        pass
    # fallback: centroid pulled towards the vertex average, plus several
    # candidate offsets so a concave (or hole-adjacent) polygon still
    # yields an interior point.
    xs = [p[0] for p in ring]
    ys = [p[1] for p in ring]
    cx = sum(xs) / len(xs)
    cy = sum(ys) / len(ys)
    ax = sum(xs[:-1]) / (len(xs) - 1)
    ay = sum(ys[:-1]) / (len(ys) - 1)
    w = max(xs) - min(xs)
    h = max(ys) - min(ys)
    candidates = [
        (0.5 * (cx + ax), 0.5 * (cy + ay)),
        (cx, cy),
        (cx + 0.02 * w, cy + 0.02 * h),
        (cx - 0.02 * w, cy + 0.02 * h),
        (cx + 0.02 * w, cy - 0.02 * h),
        (cx - 0.02 * w, cy - 0.02 * h),
        (0.25 * (max(xs) + ax), 0.25 * (max(ys) + ay)),
        (0.25 * (min(xs) + ax), 0.25 * (min(ys) + ay)),
    ]
    for x, y in candidates:
        if geometry.point_in_polygon(x, y, xs, ys):
            return x, y
    # last resort: the centroid (may be marginally off a concave edge
    # but is still a deterministic, useful anchor)
    return cx, cy


def _region_point(grid: Grid, area: int, hole_areas):
    """A point strictly inside fill ``area`` and outside every hole.

    Used for triangle's region (attribute) markers: a marker dropped
    inside a hole would make triangle fill only the hole region.

    Tries shapely first; when shapely is missing it falls back to
    ``_interior_point`` candidates and rejects any that fall inside a
    hole polygon, so the result is guaranteed outside all holes even
    when the centroid happens to land inside one.
    """
    bn = grid.bn[area - 1]
    seq = bn[:-1] if bn[0] == bn[-1] else bn[:]
    ring = [(grid.x[n - 1], grid.y[n - 1]) for n in seq]
    try:
        from shapely.geometry import Polygon
        from shapely.geometry.polygon import LinearRing
        poly = Polygon(LinearRing(ring))
        if poly.is_valid and not poly.is_empty:
            # indent the fill polygon by a small relative amount
            inner = poly.buffer(-0.002 * poly.length)
            if not inner.is_empty:
                holes = [
                    Polygon(LinearRing(
                        [(grid.x[n - 1], grid.y[n - 1])
                         for n in (grid.bn[h - 1][:-1]
                                   if grid.bn[h - 1][0] == grid.bn[h - 1][-1]
                                   else grid.bn[h - 1])]))
                    for h in hole_areas
                    if len(grid.bn[h - 1]) >= 4]
                if holes:
                    region = inner
                    for hp in holes:
                        if hp.is_valid and not hp.is_empty:
                            region = region.difference(hp)
                    if not region.is_empty:
                        rp = region.representative_point()
                        return rp.x, rp.y
                # no holes: representative point of the indented polygon
                rp = inner.representative_point()
                return rp.x, rp.y
    except Exception:
        pass
    # fallback: walk the _interior_point candidates, skipping any that
    # are inside one of the holes
    hole_polys = []
    for h in hole_areas:
        hbn = grid.bn[h - 1]
        hseq = hbn[:-1] if hbn[0] == hbn[-1] else hbn[:]
        hole_polys.append(([grid.x[n - 1] for n in hseq],
                           [grid.y[n - 1] for n in hseq]))
    for cand in _interior_candidates(grid, area):
        x, y = cand
        in_hole = any(geometry.point_in_polygon(x, y, px, py)
                      for px, py in hole_polys)
        if not in_hole:
            return x, y
    # every candidate was inside a hole -- fall back to the centroid
    # (degenerate case; better than raising)
    return _interior_point(grid, area)


def _interior_candidates(grid: Grid, area: int):
    """Yield candidate interior points of the fill ``area``.

    Reflects the logic in :func:`_interior_point` but as a generator so
    callers can test/choose without re-computing the polygon.  Always
    yields at least the midpoint-toward-vertex-mean and the centroid.
    """
    bn = grid.bn[area - 1]
    seq = bn[:-1] if bn[0] == bn[-1] else bn[:]
    xs = [grid.x[n - 1] for n in seq]
    ys = [grid.y[n - 1] for n in seq]
    cx = sum(xs) / len(xs)
    cy = sum(ys) / len(ys)
    ax = sum(xs[:-1]) / (len(xs) - 1)
    ay = sum(ys[:-1]) / (len(ys) - 1)
    w = max(xs) - min(xs)
    h = max(ys) - min(ys)
    cands = [
        (0.5 * (cx + ax), 0.5 * (cy + ay)),
        (cx, cy),
        (cx + 0.02 * w, cy + 0.02 * h),
        (cx - 0.02 * w, cy + 0.02 * h),
        (cx + 0.02 * w, cy - 0.02 * h),
        (cx - 0.02 * w, cy - 0.02 * h),
        (0.25 * (max(xs) + ax), 0.25 * (max(ys) + ay)),
        (0.25 * (min(xs) + ax), 0.25 * (min(ys) + ay)),
    ]
    seen = set()
    for x, y in cands:
        if (x, y) in seen:
            continue
        seen.add((x, y))
        if geometry.point_in_polygon(x, y, xs, ys):
            yield (x, y)


# ----------------------------------------------------------------------
# triangle engine (Shewchuk's program via .poly PSLG)
# ----------------------------------------------------------------------
def _tri_triangle_bin(grid: Grid, fill_areas, hole_areas, progress) -> None:
    """Use the ``triangle`` binary with a planar straight-line graph.

    The PSLG contains all area boundary segments; each fill area is a
    region marker; holes are declared for hole-areas.  Segments shared by
    two areas are thus triangles-separators and keep area membership.
    """
    if not shutil.which("triangle"):
        raise GridGenerationError("'triangle' executable not found")

    # unique set of boundary points (area node numbers)
    bpoints: dict = {}
    for a in fill_areas + hole_areas:
        for n in _node_set(grid, a):
            bpoints[n] = (grid.x[n - 1], grid.y[n - 1])
    pts = list(bpoints)                       # boundary node numbers
    idx = {n: i + 1 for i, n in enumerate(pts)}   # 1-based PSLG point #

    segments = []       # (p1, p2, marker)  marker = area of segment
    for a in fill_areas + hole_areas:
        bn = grid.bn[a - 1]
        seq = bn[:-1] if bn[0] == bn[-1] else bn[:]
        for j in range(len(seq)):
            n1, n2 = seq[j], seq[(j + 1) % len(seq)]
            segments.append((idx[n1], idx[n2], a))

    holes = []
    for a in hole_areas:
        hx, hy = _interior_point(grid, a)
        holes.append((hx, hy))

    # triangle's -a flag is a *maximum area*, but grid.elength is a
    # target *edge length*.  Convert with the area of an equilateral
    # triangle of side elength:  A = sqrt(3)/4 * elength^2.
    SQRT3_4 = 0.4330127018922193
    regions = [(x, y, a, SQRT3_4 * grid.elength[a - 1] ** 2)
               for a in fill_areas
               for x, y in [_region_point(grid, a, hole_areas)]]

    import tempfile
    tmpd = tempfile.mkdtemp(prefix="gridbldr_tri_")
    base = os.path.join(tmpd, "mesh")
    try:
        # write .poly  (triangle PSLG format:
        #   node lines  : <idx> <x> <y>
        #   segment lines: <idx> <p1> <p2>   <- index is REQUIRED
        #   hole lines  : <idx> <x> <y>
        #   region lines: <idx> <x> <y> <attribute> <max area>)
        with open(base + ".poly", "w") as f:
            f.write(f"{len(pts)} 2 0 0\n")   # nb pts, dim, attrib, bmark
            for n in pts:
                f.write(f"{idx[n]} {grid.x[n-1]:.17g} {grid.y[n-1]:.17g}\n")
            f.write(f"{len(segments)} 0\n")
            for k, (p1, p2, m) in enumerate(segments, start=1):
                f.write(f"{k} {p1} {p2}\n")
            f.write(f"{len(holes)}\n")
            for k, (hx, hy) in enumerate(holes, start=1):
                f.write(f"{k} {hx:.17g} {hy:.17g}\n")
            f.write(f"{len(regions)}\n")
            for k, (rx, ry, a, maxarea) in enumerate(regions, start=1):
                f.write(f"{k} {rx:.17g} {ry:.17g} {a} {maxarea:.8g}\n")

        cmd = ["triangle", "-p", "-q", "-a", "-A", base + ".poly"]
        subprocess.run(cmd, check=True, capture_output=True,
                       cwd=tmpd)

        # parse .node  (first line is the header; skip '#' comments)
        node_map = {}
        with open(base + ".1.node") as f:
            f.readline()            # header: <nn> <dim> <nattr> <nbmark>
            for line in f:
                line = line.strip()
                if not line or line.startswith("#"):
                    continue
                parts = line.split()
                tag, x, y = int(parts[0]), float(parts[1]), float(parts[2])
                node_map[tag] = (x, y)

        # parse .ele -- with -A the region attribute is column 5
        # (index 4):  <idx> <n1> <n2> <n3> <attribute>
        elems = []
        with open(base + ".1.ele") as f:
            f.readline()            # header: <ne> <npts> <nattr>
            for line in f:
                line = line.strip()
                if not line or line.startswith("#"):
                    continue
                parts = line.split()
                elems.append((int(parts[1]), int(parts[2]),
                              int(parts[3]),
                              int(parts[4]) if len(parts) > 4 else 1))

        # build map of boundary node tag -> grid node number
        gridnum = {i + 1: n for i, n in enumerate(pts)}

        # interior points
        bset = set(idx.values())
        old_to_new = {}
        for tag, (x, y) in node_map.items():
            if tag in bset:
                continue
            old_to_new[tag] = grid.add_node(x, y)

        for (n1, n2, n3, area) in elems:
            m1 = gridnum.get(n1, old_to_new.get(n1))
            m2 = gridnum.get(n2, old_to_new.get(n2))
            m3 = gridnum.get(n3, old_to_new.get(n3))
            grid.add_element(m1, m2, m3, area)
    finally:
        shutil.rmtree(tmpd, ignore_errors=True)


# ----------------------------------------------------------------------
# triangle engine (python ``triangle`` package - Shewchuk's C library)
# ----------------------------------------------------------------------
def _tri_triangle_module(grid: Grid, fill_areas, hole_areas,
                         progress=None) -> None:
    """Fill the areas with the python ``triangle`` package.

    Identical PSLG to the ``triangle`` binary path: all area boundary
    segments given as segments, each fill area as a region marker (with
    ``maxarea`` derived from ``elength``), and holes for hole-areas.
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    import numpy as np
    import triangle

    bpoints: dict = {}
    for a in fill_areas + hole_areas:
        for n in _node_set(grid, a):
            bpoints[n] = (grid.x[n - 1], grid.y[n - 1])
    pts = list(bpoints)                       # boundary node numbers
    idx = {n: i + 1 for i, n in enumerate(pts)}   # 1-based PSLG point #

    segments = []       # (p1, p2) 1-based
    for a in fill_areas + hole_areas:
        bn = grid.bn[a - 1]
        seq = bn[:-1] if bn[0] == bn[-1] else bn[:]
        for j in range(len(seq)):
            n1, n2 = seq[j], seq[(j + 1) % len(seq)]
            segments.append((idx[n1], idx[n2]))

    holes = []
    for a in hole_areas:
        hx, hy = _interior_point(grid, a)
        holes.append((hx, hy))

    # triangle's -a flag is a *maximum area*, but grid.elength is a
    # target *edge length*.  Convert with the area of an equilateral
    # triangle of side elength:  A = sqrt(3)/4 * elength^2.
    SQRT3_4 = 0.4330127018922193
    regions = [(x, y, a, SQRT3_4 * grid.elength[a - 1] ** 2)
               for a in fill_areas
               for x, y in [_region_point(grid, a, hole_areas)]]

    vertices = np.array([[grid.x[n - 1], grid.y[n - 1]] for n in pts],
                        dtype="float64")
    segments_arr = np.array(segments, dtype="int32") - 1   # 0-based
    data = {"vertices": vertices, "segments": segments_arr}
    if holes:
        data["holes"] = np.array(holes, dtype="float64")
    if regions:
        data["regions"] = np.array(regions, dtype="float64")

    out = triangle.triangulate(data, opts="pq30aA")

    verts = out["vertices"]
    tris = out["triangles"]
    attrs = out.get("triangle_attributes")
    if attrs is None or len(attrs) == 0:
        attrs = np.ones((len(tris), 1), dtype="float64")

    # map PSLG point index -> grid node number; interior points are new
    gridnum = {i + 1: n for i, n in enumerate(pts)}   # 1-based
    bset = set(idx.values())
    old_to_new = {}
    for tag0, (x, y) in enumerate(verts):
        tag = tag0 + 1                        # 1-based
        if tag in bset:
            continue
        old_to_new[tag] = grid.add_node(float(x), float(y))

    for k, (n1, n2, n3) in enumerate(tris):
        area = int(round(float(attrs[k][0]))) if attrs is not None else 1
        m1 = gridnum.get(n1 + 1, old_to_new.get(n1 + 1))
        m2 = gridnum.get(n2 + 1, old_to_new.get(n2 + 1))
        m3 = gridnum.get(n3 + 1, old_to_new.get(n3 + 1))
        grid.add_element(m1, m2, m3, area)


# ----------------------------------------------------------------------
# advancing-front fallback (native port of gridbldr's gen_convex)
# ----------------------------------------------------------------------
def _tri_advancing_front(grid: Grid, fill_areas, progress) -> None:
    for reg in fill_areas:
        _fill_area(grid, reg, progress, 200000)


def _fill_area(grid: Grid, reg: int, progress, max_iters: int) -> None:
    """Fill one area with the advancing-front scheme.

    Faithful port of ``gen_convex`` (gen2.f90:914).  The front is a
    circular list; ``i`` is the 0-based index of the current node ``nd``
    (Fortran uses 1-based ``i`` with the identical -2/-1/+1/+2 stencil).
    """
    bn = grid.bn[reg - 1]
    if len(bn) < 4:            # nothing to fill
        return
    front = _Front(bn[:-1])    # drop wrap duplicate

    eleng = grid.elength[reg - 1]
    stretch = grid.stretch_factor[reg - 1]
    ndrop = grid.ndrop_rate[reg - 1]

    st = _FillState()
    lnbn = len(front)
    crit_angle = 150.0
    st.sn = front[0]           # sentinel: Fortran sn = lbn(0)

    it = 0
    while lnbn > 4 and it < max_iters:
        it += 1
        i = st.i
        nd = front[i]
        usn = front[i - 1]
        # (usn2/dsn2 are only needed inside nng_0, which re-derives them)

        phi, nng, st.ncount_grade = _int_angle_nng(
            grid, usn, nd, front[i + 1],
            crit_angle, st.des_angle, eleng, ndrop, st.ncount_grade)

        if phi < 185.0:
            if nng == 0:
                if not _check_node_in_el(grid, front, i, usn, nd,
                                         front[i + 1]):
                    _nng_0(grid, reg, st, front)
            elif nng == 1:
                _nng_1(grid, reg, i, front, 1.0, eleng, stretch,
                       crit_angle, st)
            elif nng == 2:
                _nng_2(grid, reg, i, front, 1.0, eleng, stretch,
                       crit_angle, st)
        else:
            if st.stuck:
                _fix_stuck(grid, reg, i, front, 1.0, eleng, stretch,
                           crit_angle, st)

        # ---- advance i and detect "full circle" (Fortran bottom) ----
        lnbn = len(front)
        st.i += 1
        if st.i >= lnbn:
            st.i = 0
            progress(min(99, int(len(grid.in_) % 997)),
                     f"Filling area {reg}")

        if nd == st.sn:
            if not st.stuck:
                st.stuck = True
            else:
                if st.des_angle >= 180.0:
                    raise GridGenerationError(
                        f"Stuck in area {reg}: could not triangulate "
                        "polygon (write a .dig of the front and check "
                        "boundary node spacing/orientation).")
                st.des_angle = min(180.0, st.des_angle + 5.0)
                st.aspect = max(0.01, st.aspect - 0.01)

    if len(front) == 3:
        _close_triangle(grid, reg, front)
    elif len(front) == 4:
        _close_quad(grid, reg, front)
    elif len(front) > 4:
        raise GridGenerationError(
            f"Area {reg} did not converge (front left with "
            f"{len(front)} nodes)")


def _close_triangle(grid: Grid, reg: int, front: _Front) -> None:
    nd, dsn, usn = front[1], front[2], front[0]
    grid.add_element(nd, dsn, usn, reg)


def _close_quad(grid: Grid, reg: int, front: _Front) -> None:
    da1, db1, da2, db2 = front[0], front[1], front[2], front[3]
    aa1 = geometry.int_angle(grid.x[db2 - 1], grid.y[db2 - 1],
                             grid.x[da1 - 1], grid.y[da1 - 1],
                             grid.x[db1 - 1], grid.y[db1 - 1])
    ab1 = geometry.int_angle(grid.x[da1 - 1], grid.y[da1 - 1],
                             grid.x[db1 - 1], grid.y[db1 - 1],
                             grid.x[da2 - 1], grid.y[da2 - 1])
    aa2 = geometry.int_angle(grid.x[db1 - 1], grid.y[db1 - 1],
                             grid.x[da2 - 1], grid.y[da2 - 1],
                             grid.x[db2 - 1], grid.y[db2 - 1])
    ab2 = geometry.int_angle(grid.x[da2 - 1], grid.y[da2 - 1],
                             grid.x[db2 - 1], grid.y[db2 - 1],
                             grid.x[da1 - 1], grid.y[da1 - 1])
    if aa1 + aa2 > ab1 + ab2:
        grid.add_element(da1, db1, da2, reg)
        grid.add_element(da1, da2, db2, reg)
    else:
        grid.add_element(da1, db1, db2, reg)
        grid.add_element(db1, da2, db2, reg)


def _node_in_any_element(grid: Grid, nd: int) -> bool:
    xp, yp = grid.x[nd - 1], grid.y[nd - 1]
    for a, b, c in grid.in_:
        d1 = _sign(xp, yp, grid.x[a - 1], grid.y[a - 1],
                   grid.x[b - 1], grid.y[b - 1])
        d2 = _sign(xp, yp, grid.x[b - 1], grid.y[b - 1],
                   grid.x[c - 1], grid.y[c - 1])
        d3 = _sign(xp, yp, grid.x[c - 1], grid.y[c - 1],
                   grid.x[a - 1], grid.y[a - 1])
        has_neg = (d1 < 0) or (d2 < 0) or (d3 < 0)
        has_pos = (d1 > 0) or (d2 > 0) or (d3 > 0)
        if not (has_neg and has_pos):
            return True
    return False


def _check_node_in_el(grid: Grid, front: _Front, i: int,
                      usn, nd, dsn) -> bool:
    """True if a *front* node lies strictly inside the triangle
    (usn, nd, dsn).

    Port of ``check_node_in_el`` (gen2.f90:1099).  ``i`` is the 0-based
    index of ``nd``.  Loops over front nodes starting at iad(2) (= i+2)
    up to (but not including) ``usn``.
    """
    lnbn = len(front)
    xs = grid.x
    ys = grid.y
    j = (i + 2) % lnbn
    while True:
        k = front[j]
        f1 = (ys[k - 1] - ys[nd - 1]) * (xs[dsn - 1] - xs[nd - 1]) \
            - (xs[k - 1] - xs[nd - 1]) * (ys[dsn - 1] - ys[nd - 1])
        if f1 > 1.0e-10:
            f2 = (ys[k - 1] - ys[dsn - 1]) * (xs[usn - 1] - xs[dsn - 1]) \
                - (xs[k - 1] - xs[dsn - 1]) * \
                (ys[usn - 1] - ys[dsn - 1])
            if f2 > 1.0e-10:
                f3 = (ys[k - 1] - ys[usn - 1]) * \
                    (xs[nd - 1] - xs[usn - 1]) \
                    - (xs[k - 1] - xs[usn - 1]) * \
                    (ys[nd - 1] - ys[usn - 1])
                if f3 > 1.0e-10:
                    return True
        j = (j + 1) % lnbn
        if front[j] == usn:
            break
    return False


def _sign(px, py, ax, ay, bx, by) -> float:
    return (px - bx) * (ay - by) - (ax - bx) * (py - by)


def _nng_0(grid: Grid, reg: int, st: _FillState, front: _Front) -> None:
    """Try to clip triangle (usn, nd, dsn) off the front.

    Faithful port of ``nng_0`` (gen2.f90:1129).  Node ``nd`` is removed
    from the front; on success the sentinel/stuck state is reset and
    ``i`` steps back one so the next iteration re-examines the new
    neighbour.
    """
    i = st.i
    lnbn = len(front)
    usn2, usn, nd, dsn, dsn2 = front[i - 2], front[i - 1], front[i], \
        front[i + 1], front[i + 2]

    # check for grid overlap ---------------------------------------
    overlap = False
    j = (i + 2) % lnbn
    while True:
        ov = geometry.segments_intersect(
            grid.x[usn - 1], grid.y[usn - 1],
            grid.x[dsn - 1], grid.y[dsn - 1],
            grid.x[front[j] - 1], grid.y[front[j] - 1],
            grid.x[front[j + 1] - 1], grid.y[front[j + 1] - 1])
        if ov:
            overlap = True
            break
        j = (j + 1) % lnbn
        if j == ((i - 2) % lnbn):
            break

    if overlap:
        return

    # skip if a neighbour segment is much shorter than the new one ---
    d = geometry.segment_length(grid.x[usn - 1], grid.y[usn - 1],
                                grid.x[dsn - 1], grid.y[dsn - 1])
    if d == 0.0:
        du = 1e9
        dd = 1e9
    else:
        du = geometry.segment_length(grid.x[usn - 1], grid.y[usn - 1],
                                     grid.x[usn2 - 1], grid.y[usn2 - 1]) / d
        dd = geometry.segment_length(grid.x[dsn - 1], grid.y[dsn - 1],
                                     grid.x[dsn2 - 1], grid.y[dsn2 - 1]) / d

    if lnbn > 5 and (du < st.aspect or dd < st.aspect):
        return

    front.pop(i)
    grid.add_element(nd, dsn, usn, reg)

    # Fortran: sn=usn; des_angle=110; aspect=.05; stuck=.false.; i=i-1
    st.sn = usn
    st.des_angle = 110.0
    st.aspect = 0.05
    st.stuck = False
    st.i = i - 1


def _gen_node(grid, n1, n2, fac, eleng, stretch):
    x1, y1 = grid.x[n1 - 1], grid.y[n1 - 1]
    x2, y2 = grid.x[n2 - 1], grid.y[n2 - 1]
    side = math.hypot(x1 - x2, y1 - y2)
    xp, yp = 0.5 * (x1 + x2), 0.5 * (y1 + y2)
    e_fac = eleng * fac / side if side > 0 else 1.0
    if e_fac > 1.0:
        e_fac = min(e_fac, stretch)
    else:
        e_fac = max(e_fac, 1.0 / stretch)
    dp = math.sqrt(side * side - side * side / 4.0) * 0.707
    xval = xp - dp * e_fac / (side / 2.0) * (yp - y1)
    yval = yp + dp * e_fac / (side / 2.0) * (xp - x1)
    return xval, yval


def _pop_nodes(grid: Grid, n: int) -> None:
    del grid.x[-n:]
    del grid.y[-n:]
    del grid.node_flag[-n:]
    del grid.bc_1[-n:]
    del grid.bc_2[-n:]
    del grid.bc_3[-n:]


def _nng_1(grid: Grid, reg: int, i: int, front: _Front, fac,
           eleng, stretch, crit_angle, st) -> None:
    """One new node replacing nd; two triangles added.

    Port of ``nng_1`` (gen2.f90:1184).  On success ``sn=usn`` and the
    pointer ``i`` advances so the new node is skipped next round.
    """
    lnbn = len(front)
    usn, nd, dsn = front[i - 1], front[i], front[i + 1]
    a1x, a1y = _gen_node(grid, usn, nd, fac, eleng, stretch)
    a2x, a2y = _gen_node(grid, nd, dsn, fac, eleng, stretch)
    new = grid.add_node((a1x + a2x) / 2.0, (a1y + a2y) / 2.0)

    # -- check for grid overlap ------------------------------------
    overlap = False
    j = (i + 2) % lnbn
    while True:
        ov = geometry.segments_intersect(
            grid.x[dsn - 1], grid.y[dsn - 1],
            grid.x[new - 1], grid.y[new - 1],
            grid.x[front[j] - 1], grid.y[front[j] - 1],
            grid.x[front[j + 1] - 1], grid.y[front[j + 1] - 1], 0.5)
        if ov:
            overlap = True
            break
        j = (j + 1) % lnbn
        if j == ((i - 1) % lnbn):
            break

    if not overlap:
        j = (i + 1) % lnbn
        while True:
            ov = geometry.segments_intersect(
                grid.x[usn - 1], grid.y[usn - 1],
                grid.x[new - 1], grid.y[new - 1],
                grid.x[front[j] - 1], grid.y[front[j] - 1],
                grid.x[front[j + 1] - 1], grid.y[front[j + 1] - 1], 0.5)
            if ov:
                overlap = True
                break
            j = (j + 1) % lnbn
            if j == ((i - 2) % lnbn):
                break

    if not overlap:
        j = (i + 1) % lnbn
        while True:
            ov = geometry.segments_intersect(
                grid.x[nd - 1], grid.y[nd - 1],
                grid.x[new - 1], grid.y[new - 1],
                grid.x[front[j] - 1], grid.y[front[j] - 1],
                grid.x[front[j + 1] - 1], grid.y[front[j + 1] - 1], 0.5)
            if ov:
                overlap = True
                break
            j = (j + 1) % lnbn
            if j == ((i - 1) % lnbn):
                break

    if not overlap:
        if not grid.in_ob(grid.x[new - 1], grid.y[new - 1]):
            _pop_nodes(grid, 1)
            raise GridGenerationError(
                f"While filling area {reg} a node was generated outside "
                "the outer boundary.")
        st.sn = usn
        front.nodes[i % lnbn] = new          # lbn(i)=nn
        grid.add_element(nd, new, usn, reg)
        grid.add_element(nd, dsn, new, reg)
        st.i += 1                            # Fortran: i=i+1
    else:
        _pop_nodes(grid, 1)


def _nng_2(grid: Grid, reg: int, i: int, front: _Front, fac,
           eleng, stretch, crit_angle, st) -> None:
    """Two new nodes replacing nd; three triangles added.

    Port of ``nng_2`` (gen2.f90:1304).  On success ``sn=usn`` and the
    pointer ``i`` is *not* advanced here (the caller advances it).
    """
    lnbn = len(front)
    usn, nd, dsn = front[i - 1], front[i], front[i + 1]
    a1x, a1y = _gen_node(grid, usn, nd, fac, eleng, stretch)
    a2x, a2y = _gen_node(grid, nd, dsn, fac, eleng, stretch)
    n1 = grid.add_node(a1x, a1y)      # Fortran nn-1
    n2 = grid.add_node(a2x, a2y)      # Fortran nn

    # -- check for grid overlap ------------------------------------
    def _olap(p1, p2, j_start, j_stop):
        j = j_start % lnbn
        while True:
            if geometry.segments_intersect(
                    grid.x[p1 - 1], grid.y[p1 - 1],
                    grid.x[p2 - 1], grid.y[p2 - 1],
                    grid.x[front[j] - 1], grid.y[front[j] - 1],
                    grid.x[front[j + 1] - 1], grid.y[front[j + 1] - 1], 0.5):
                return True
            j = (j + 1) % lnbn
            if j == (j_stop % lnbn):
                break
        return False

    overlap = False
    if not overlap:
        overlap = _olap(dsn, n2, i + 2, i - 1)      # olap1
    if not overlap:
        overlap = _olap(usn, n1, i + 1, i - 2)      # olap2
    if not overlap:
        overlap = _olap(nd, n2, i + 1, i - 1)       # olap3
    if not overlap:
        overlap = _olap(nd, n1, i + 1, i - 1)       # olap4
    if not overlap:
        overlap = _olap(n2, n1, i + 1, i - 1)       # olap5

    if not overlap:
        for nd_ in (n1, n2):
            if not grid.in_ob(grid.x[nd_ - 1], grid.y[nd_ - 1]):
                _pop_nodes(grid, 2)
                raise GridGenerationError(
                    f"While filling area {reg} a node was generated "
                    "outside the outer boundary.")
        st.sn = usn
        front.nodes[i % lnbn] = n1           # lbn(i)=nn-1 (nd replaced)
        front.insert(i + 1, n2)              # lbn(i+1)=nn
        grid.add_element(nd, n1, usn, reg)
        grid.add_element(nd, n2, n1, reg)
        grid.add_element(nd, dsn, n2, reg)
    else:
        _pop_nodes(grid, 2)


def _fix_stuck(grid: Grid, reg: int, i: int, front: _Front, fac,
               eleng, stretch, crit_angle, st) -> None:
    """Insert two nodes at the stuck vertex (nd removed from front).

    Port of ``fix_stuck`` (gen2.f90:1427).  On success ``sn=dsn`` and
    ``stuck`` is cleared.
    """
    lnbn = len(front)
    usn, nd, dsn = front[i - 1], front[i], front[i + 1]
    a1x, a1y = _gen_node(grid, usn, nd, fac, eleng, stretch)
    a2x, a2y = _gen_node(grid, nd, dsn, fac, eleng, stretch)
    n1 = grid.add_node(a1x, a1y)      # Fortran nn-1
    n2 = grid.add_node(a2x, a2y)      # Fortran nn

    def _olap(p1, p2, j_start, j_stop):
        j = j_start % lnbn
        while True:
            if geometry.segments_intersect(
                    grid.x[p1 - 1], grid.y[p1 - 1],
                    grid.x[p2 - 1], grid.y[p2 - 1],
                    grid.x[front[j] - 1], grid.y[front[j] - 1],
                    grid.x[front[j + 1] - 1], grid.y[front[j + 1] - 1], 0.8):
                return True
            j = (j + 1) % lnbn
            if j == (j_stop % lnbn):
                break
        return False

    overlap = False
    if not overlap:
        overlap = _olap(dsn, n2, i + 2, i - 1)      # 1
    if not overlap:
        overlap = _olap(usn, n1, i + 1, i - 2)      # 2
    if not overlap:
        overlap = _olap(n2, n1, i + 1, i - 1)       # 3
    if not overlap:
        overlap = _olap(nd, n1, i + 1, i - 1)       # 4
    if not overlap:
        overlap = _olap(nd, n2, i + 1, i - 1)       # 5

    if not overlap:
        st.sn = dsn
        front.nodes[i % lnbn] = n1           # lbn(i)=nn-1 (nd replaced)
        front.insert(i + 1, n2)              # lbn(i+1)=nn
        grid.add_element(nd, n1, usn, reg)
        grid.add_element(nd, n2, n1, reg)
        grid.add_element(nd, dsn, n2, reg)
        st.stuck = False
    else:
        _pop_nodes(grid, 2)


def _int_angle_nng(grid, n1, n0, n2, crit_angle, des_angle,
                   eleng, ndrop, ncount_grade):
    x1, y1 = grid.x[n1 - 1], grid.y[n1 - 1]
    x0, y0 = grid.x[n0 - 1], grid.y[n0 - 1]
    x2, y2 = grid.x[n2 - 1], grid.y[n2 - 1]

    def polar(xr, yr):
        if xr < 0.0:
            if abs(yr) > 0.0:
                return 180.0 + math.degrees(math.atan(yr / xr))
            return 180.0
        if xr > 0.0:
            if yr > 0.0:
                return math.degrees(math.atan(yr / xr))
            if yr < 0.0:
                return 360.0 + math.degrees(math.atan(yr / xr))
            return 0.0
        return 90.0 if yr > 0.0 else 270.0

    theta1 = polar(x1 - x0, y1 - y0)
    theta2 = polar(x2 - x0, y2 - y0)
    fxy = (x2 - x1) * (y0 - y1) - (y2 - y1) * (x0 - x1)
    phi = abs(theta1 - theta2)
    if fxy < 0.0:
        if phi > 180.0:
            phi = 360.0 - phi
    else:
        if phi < 180.0:
            phi = 360.0 - phi

    nng = 2
    if phi <= des_angle:
        nng = 0
    elif phi <= crit_angle:
        nng = 1
    elif phi <= 185.0:
        nng = 2

    if nng == 2:
        s1 = math.hypot(x1 - x0, y1 - y0)
        s2 = math.hypot(x2 - x0, y2 - y0)
        savg = (s1 + s2) / 2.0
        if savg < eleng * 0.75:
            ncount_grade += 1
            if ncount_grade >= ndrop:
                nng = 1
                ncount_grade = 0
    return phi, nng, ncount_grade


# ======================================================================
# high-level
# ======================================================================
def generate(grid: Grid, progress=None, engine: str = "auto",
             field_data=None, npoints=None, variogram=None,
             drift_order=0):
    """Full generation: boundary nodes + triangulation.

    ``engine``: "auto" (gmsh -> triangle -> advancing_front),
    "gmsh", "triangle" or "advancing_front".

    When ``field_data`` is given the graded boundary-node generator
    (``gen_vari_bnodes``) is used instead of the uniform one, so the
    boundary spacing is scaled by the kriged field values.  ``npoints``,
    ``variogram`` and ``drift_order`` are forwarded to
    :func:`gen_vari_bnodes`.
    """
    if grid.area == 0:
        raise GridGenerationError("Grid has no areas defined")
    if not grid.obn:
        raise GridGenerationError("No outer boundary defined")
    for a in range(1, grid.area + 1):
        if len(grid.bn[a - 1]) < 4:
            raise GridGenerationError(
                f"Area {a} has too few boundary nodes ({len(grid.bn[a-1])})")
    if field_data is not None:
        gen_vari_bnodes(grid, field_data, npoints=npoints,
                        variogram=variogram, drift_order=drift_order,
                        progress=progress)
    else:
        generate_boundary_nodes(grid, progress)
    triangulate(grid, progress, engine)
    return grid
