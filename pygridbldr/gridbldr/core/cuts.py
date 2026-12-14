"""Mesh cuts (FEFLOW-style addlines) - port of ``cuts.f90``.

A *cut* is a polyline drawn across the (yet unfilled) area polygons of a
``.gen`` file.  Applying a cut splits the area *boundary* lists and adds
nodes along the cut, so that the subsequent mesh fill treats the two
sides as separate areas.  Triangles are **not** split here - this
mirrors the Fortran, where ``process_gen_file`` rebuilds the boundaries
and calls ``add_cut`` before the mesh is filled.

Implemented (all from ``cuts.f90``):

- ``process_gen_file``      read a ``.gen`` and split area boundaries
                            along every cut line it contains
- ``add_cut``               repeatedly analyze + tie-in one cut line
- ``analyze_cut``           find all intercepts of the cut with the
                            current area-boundary segments
- ``calc_al_ae``            decide which area the cut is leaving /
                            entering at each intercept
- ``extend_cut_upstream`` / ``extend_cut_downstream``
- ``tie_in_cut``            create nodes on the cut and split the
                            area boundaries
- boundary helpers          ``update_area_boundary`` and
                            ``update_outer_boundary`` (gen2.f90)

The segment topology is taken from :meth:`Grid.calc_segments`, which
matches ``calc_segments`` in cuts.f90 (``seg_node``/``seg_area``).
"""
from __future__ import annotations

import math
from typing import Dict, List, Sequence, Tuple

from .grid import Grid
from .geometry import int_angle


# ======================================================================
# small topology helpers (segments / node lookup)
# ======================================================================
def _nearest_node(grid: Grid, x: float, y: float) -> int:
    """Nearest node number to (x, y); port of ``gen_find_node``."""
    best = 1
    best_d = float("inf")
    for i in range(grid.nn):
        d = math.hypot(x - grid.x[i], y - grid.y[i])
        if d < best_d:
            best_d = d
            best = i + 1
    return best


def _direct(xm, ym, x1, y1, x2, y2) -> bool:
    """Cross-product side test (gen2.f90 ``direct``)."""
    f1 = (ym - y1) * (x2 - x1) - (xm - x1) * (y2 - y1)
    return f1 > 0.0


def _find_dsn(grid: Grid, segs: Sequence[list], karea: int,
              nopp: int, nhere: int) -> int:
    """Find the node ``nfind`` such that segment (nhere, nfind) bounds
    area ``karea`` and ``nfind != nopp`` (cuts.f90 ``find_dsn``).

    Returns the node number, or ``nhere`` if none is found.
    """
    for j, s in enumerate(segs):
        n1, n2 = s[0], s[1]
        if n1 == nhere and n2 != nopp:
            if s[2] == karea or s[3] == karea:
                return n2
        elif n2 == nhere and n1 != nopp:
            if s[2] == karea or s[3] == karea:
                return n1
    return nhere


# ======================================================================
# boundary insertion helpers (gen2.f90 update_area/outer_boundary)
# ======================================================================
def _update_area_boundary(grid: Grid, narea: int, un: int, new: int) -> None:
    """Insert ``new`` immediately after ``un`` in area ``narea``'s
    boundary list (gen2.f90 ``update_area_boundary``)."""
    bn = grid.bn[narea - 1]          # Python layout: real nodes + wrap at end
    if new in bn:
        return
    k = None
    for i, n in enumerate(bn):
        if n == un:
            k = i
            break
    if k is None:
        return
    bn.insert(k + 1, new)
    # keep the wrap consistent: bn[0] must equal bn[-1]
    if bn[0] != bn[-1]:
        bn[0] = bn[-1]
    grid.bn[narea - 1] = bn


def _update_outer_boundary(grid: Grid, un: int, new: int) -> None:
    """Insert ``new`` immediately after ``un`` in the outer boundary
    list (gen2.f90 ``update_outer_boundary``)."""
    obn = list(grid.obn[1:]) if grid.obn and grid.obn[0] == 0 else \
        list(grid.obn)
    if new in obn:
        return
    k = None
    for i, n in enumerate(obn):
        if n == un:
            k = i
            break
    if k is None:
        return
    obn.insert(k + 1, new)
    grid.set_outer_boundary(obn)


# ======================================================================
# calc_al_ae  (cuts.f90 calc_al_ae)
# ======================================================================
def _calc_al_ae(grid: Grid, segs: Sequence[list], idx: int,
                xi: List[float], yi: List[float], nsg: List[int],
                rs: List[float], nct: List[int], rc: List[float],
                al: List[int], ae: List[int], usne: List[int],
                usnl: List[int], xcut: List[float], ycut: List[float],
                ) -> bool:
    """Set the area/entered (ae) and area/left (al) for intercept
    ``idx``; return ``skip`` (drop this intercept).

    Mirrors cuts.f90 ``calc_al_ae``.
    """
    # reject duplicates of an earlier intercept
    for i in range(1, idx):
        if (abs(xi[i] - xi[idx]) < 1e-37 and
                abs(yi[i] - yi[idx]) < 1e-37):
            return True
    s = segs[nsg[idx] - 1]
    a1, a2 = s[2], s[3]
    n1, n2 = s[0], s[1]
    nc_ds = nct[idx] + 1     # cut node downstream of intercept (1-based)

    if 0.0 < rs[idx] < 1.0:
        entering = _direct(xcut[nc_ds - 1], ycut[nc_ds - 1],
                           grid.x[n1 - 1], grid.y[n1 - 1],
                           grid.x[n2 - 1], grid.y[n2 - 1])
        if entering:
            ae[idx], usne[idx] = a1, n1
            al[idx], usnl[idx] = a2, n2
        else:
            ae[idx], usne[idx] = a2, n2
            al[idx], usnl[idx] = a1, n1
        return False

    # special case: intercept hits an existing node
    if abs(rc[idx] - 1.0) < 1e-37:
        xds = xcut[nct[idx] - 1] * (-0.1) + xcut[nc_ds - 1] * 1.1
        yds = ycut[nct[idx] - 1] * (-0.1) + ycut[nc_ds - 1] * 1.1
    else:
        xds = xcut[nc_ds - 1]
        yds = ycut[nc_ds - 1]

    if abs(rs[idx] - 1.0) < 1e-37:      # hit downstream node -> n3
        n3 = _find_dsn(grid, segs, a1, n1, n2)
        phi = int_angle(grid.x[n1 - 1], grid.y[n1 - 1],
                        grid.x[n2 - 1], grid.y[n2 - 1],
                        grid.x[n3 - 1], grid.y[n3 - 1])
        phi2 = int_angle(grid.x[n1 - 1], grid.y[n1 - 1],
                         grid.x[n2 - 1], grid.y[n2 - 1], xds, yds)
        if phi2 < phi:
            ae[idx], usne[idx] = a1, n1
            al[idx], usnl[idx] = a2, n3
            return False
        n3 = _find_dsn(grid, segs, a2, n1, n2)
        phi = int_angle(grid.x[n3 - 1], grid.y[n3 - 1],
                        grid.x[n2 - 1], grid.y[n2 - 1],
                        grid.x[n1 - 1], grid.y[n1 - 1])
        phi2 = int_angle(grid.x[n3 - 1], grid.y[n3 - 1],
                         grid.x[n2 - 1], grid.y[n2 - 1], xds, yds)
        if phi2 < phi:
            ae[idx], usne[idx] = a2, n3
            al[idx], usnl[idx] = a1, n2
            return False
        return True
    else:                               # hit upstream node -> n0
        n0 = _find_dsn(grid, segs, a1, n2, n1)
        phi = int_angle(grid.x[n0 - 1], grid.y[n0 - 1],
                        grid.x[n1 - 1], grid.y[n1 - 1],
                        grid.x[n2 - 1], grid.y[n2 - 1])
        phi2 = int_angle(grid.x[n0 - 1], grid.y[n0 - 1],
                         grid.x[n1 - 1], grid.y[n1 - 1], xds, yds)
        if phi2 < phi:
            ae[idx], usne[idx] = a1, n0
            al[idx], usnl[idx] = a2, n2
            return False
        n0 = _find_dsn(grid, segs, a2, n2, n1)
        phi = int_angle(grid.x[n2 - 1], grid.y[n2 - 1],
                        grid.x[n1 - 1], grid.y[n1 - 1],
                        grid.x[n0 - 1], grid.y[n0 - 1])
        phi2 = int_angle(grid.x[n2 - 1], grid.y[n2 - 1],
                         grid.x[n1 - 1], grid.y[n1 - 1], xds, yds)
        if phi2 < phi:
            ae[idx], usne[idx] = a2, n2
            al[idx], usnl[idx] = a1, n0
            return False
        return True


# ======================================================================
# cut extension  (cuts.f90 extend_cut_upstream / downstream)
# ======================================================================
def _extend_cut_downstream(grid: Grid, segs: Sequence[list],
                           xcut: List[float], ycut: List[float]) -> None:
    """Extend the cut past its downstream end until it meets a
    segment (cuts.f90 ``extend_cut_downstream``)."""
    ncut = len(xcut)
    rext = 1e20
    xc1, yc1 = xcut[ncut - 2], ycut[ncut - 2]
    xc2, yc2 = xcut[ncut - 1], ycut[ncut - 1]
    for s in segs:
        n1, n2 = s[0], s[1]
        xs1, ys1 = grid.x[n1 - 1], grid.y[n1 - 1]
        xs2, ys2 = grid.x[n2 - 1], grid.y[n2 - 1]
        del_ = (xs1 - xs2) * (yc2 - yc1) - (ys1 - ys2) * (xc2 - xc1)
        del2 = (xc1 - xc2) * (ys2 - ys1) - (yc1 - yc2) * (xs2 - xs1)
        if abs(del_) > 0.0 and abs(del2) > 0.0:
            rseg = 1. - ((yc2 - yc1) * (xc2 - xs2) -
                         (xc2 - xc1) * (yc2 - ys2)) / del_
            rtmp = 1. - ((ys2 - ys1) * (xs2 - xc2) -
                         (xs2 - xs1) * (ys2 - yc2)) / del2
            if (0.0 <= rseg <= 1.0 and rtmp < rext and rtmp > 0.0):
                rext = rtmp + 0.01
    xcut.append(xc1 * (1.0 - rext) + xc2 * rext)
    ycut.append(yc1 * (1.0 - rext) + yc2 * rext)


def _extend_cut_upstream(grid: Grid, segs: Sequence[list],
                         xcut: List[float], ycut: List[float]) -> None:
    """Extend the cut before its upstream end (cuts.f90)."""
    ncut = len(xcut)
    rext = -1e20
    xc1, yc1 = xcut[0], ycut[0]
    xc2, yc2 = xcut[1], ycut[1]
    for s in segs:
        n1, n2 = s[0], s[1]
        xs1, ys1 = grid.x[n1 - 1], grid.y[n1 - 1]
        xs2, ys2 = grid.x[n2 - 1], grid.y[n2 - 1]
        del_ = (xs1 - xs2) * (yc2 - yc1) - (ys1 - ys2) * (xc2 - xc1)
        del2 = (xc1 - xc2) * (ys2 - ys1) - (yc1 - yc2) * (xs2 - xs1)
        if abs(del_) > 0.0 and abs(del2) > 0.0:
            rseg = 1. - ((yc2 - yc1) * (xc2 - xs2) -
                         (xc2 - xc1) * (yc2 - ys2)) / del_
            rtmp = 1. - ((ys2 - ys1) * (xs2 - xc2) -
                         (xs2 - xs1) * (ys2 - yc2)) / del2
            if (0.0 <= rseg <= 1.0 and rtmp > rext and rtmp < 1.0):
                rext = rtmp - 0.01
    xcut.insert(0, xc1 * (1.0 - rext) + xc2 * rext)
    ycut.insert(0, yc1 * (1.0 - rext) + yc2 * rext)


# ======================================================================
# analyze_cut  (cuts.f90 analyze_cut)
# ======================================================================
def _analyze_cut(grid: Grid, segs: Sequence[list],
                 xcut: List[float], ycut: List[float],
                 st: Dict) -> bool:
    """Compute all intercepts of the cut with the boundary segments and
    produce the intercept state in ``st``.  Returns ``split`` = True if
    the cut crosses an area a second time (and must be truncated).

    Intercept arrays (1-based, index 0 unused):

    - ``xi``/``yi``    coordinates of each intercept
    - ``nsg``          boundary segment number
    - ``rs``           fraction along the segment of the intercept
    - ``nct``          cut segment number
    - ``rc``           fraction along the cut segment
    - ``al``/``ae``    area left / area entered
    - ``usne``/``usnl``  up/downstream nodes on usn/dsn side
    """
    ncut = len(xcut)
    extended = False
    while True:
        ncut = len(xcut)      # extensions mutate xcut/ycut in-place
        n_int = 0
        xi = [0.0]
        yi = [0.0]
        nsg = [0]
        rs = [0.0]
        nct = [0]
        rc = [0.0]
        al = [-1]
        ae = [-1]
        usne = [0]
        usnl = [0]
        for i in range(ncut - 1):          # loop over cut segments
            xc1, yc1 = xcut[i], ycut[i]
            xc2, yc2 = xcut[i + 1], ycut[i + 1]
            for j, s in enumerate(segs, start=1):   # loop over segments
                n1, n2 = s[0], s[1]
                xs1, ys1 = grid.x[n1 - 1], grid.y[n1 - 1]
                xs2, ys2 = grid.x[n2 - 1], grid.y[n2 - 1]
                del_ = (xs1 - xs2) * (yc2 - yc1) - \
                    (ys1 - ys2) * (xc2 - xc1)
                del2 = (xc1 - xc2) * (ys2 - ys1) - \
                    (yc1 - yc2) * (xs2 - xs1)
                if abs(del_) > 0.0 and abs(del2) > 0.0:
                    rseg = 1. - ((yc2 - yc1) * (xc2 - xs2) -
                                 (xc2 - xc1) * (yc2 - ys2)) / del_
                    rcut = 1. - ((ys2 - ys1) * (xs2 - xc2) -
                                 (xs2 - xs1) * (ys2 - yc2)) / del2
                    if (0.0 <= rseg <= 1.0 and 0.0 <= rcut <= 1.0):
                        # skip this one if rcut=0 and not the first cut
                        # segment (the Fortran *exits* the segment loop)
                        if rcut < 1e-10 and i > 0:
                            break
                        x_tmp = xs1 * (1.0 - rseg) + xs2 * rseg
                        y_tmp = ys1 * (1.0 - rseg) + ys2 * rseg
                        repeat = False
                        for k in range(1, n_int + 1):
                            if (abs(x_tmp - xi[k]) < 1e-5 and
                                    abs(y_tmp - yi[k]) < 1e-5):
                                repeat = True
                                break
                        if repeat:
                            continue
                        n_int += 1
                        xi.append(x_tmp)
                        yi.append(y_tmp)
                        nsg.append(j)
                        rs.append(rseg)
                        nct.append(i + 1)
                        rc.append(rcut)
                        al.append(0)
                        ae.append(0)
                        usne.append(0)
                        usnl.append(0)
                        skip = _calc_al_ae(grid, segs, n_int, xi, yi, nsg,
                                           rs, nct, rc, al, ae, usne, usnl,
                                           xcut, ycut)
                        if skip:
                            n_int -= 1
                            for arr in (xi, yi, nsg, rs, nct, rc, al, ae,
                                        usne, usnl):
                                arr.pop()
        # ---- decide whether the cut needs extending -----------------
        if n_int == 0:
            if not extended:
                _extend_cut_upstream(grid, segs, xcut, ycut)
                _extend_cut_downstream(grid, segs, xcut, ycut)
                extended = True
                continue
            st.update(n_int=0)
            return False
        else:
            if nct[1] != 1 and al[1] != 0:
                _extend_cut_upstream(grid, segs, xcut, ycut)
                continue
            if nct[n_int] != ncut - 1 and ae[n_int] != 0:
                _extend_cut_downstream(grid, segs, xcut, ycut)
                continue
        break

    # ---- sort intercepts along the cut (insertion sort) -------------
    for j in range(2, n_int + 1):
        ia = nct[j]
        b = xi[j]
        c = yi[j]
        id_ = nsg[j]
        e = rc[j]
        f = rs[j]
        ig = ae[j]
        ih = usne[j]
        ii = al[j]
        ij = usnl[j]
        for i in range(j - 1, 0, -1):
            if nct[i] < ia or (nct[i] == ia and rc[i] < e):
                nct[i + 1] = ia
                xi[i + 1] = b
                yi[i + 1] = c
                nsg[i + 1] = id_
                rc[i + 1] = e
                rs[i + 1] = f
                ae[i + 1] = ig
                usne[i + 1] = ih
                al[i + 1] = ii
                usnl[i + 1] = ij
                break
            nct[i + 1] = nct[i]
            rs[i + 1] = rs[i]
            xi[i + 1] = xi[i]
            yi[i + 1] = yi[i]
            nsg[i + 1] = nsg[i]
            rc[i + 1] = rc[i]
            ae[i + 1] = ae[i]
            usne[i + 1] = usne[i]
            al[i + 1] = al[i]
            usnl[i + 1] = usnl[i]
        else:
            i = 0
            nct[i + 1] = ia
            xi[i + 1] = b
            yi[i + 1] = c
            nsg[i + 1] = id_
            rc[i + 1] = e
            rs[i + 1] = f
            ae[i + 1] = ig
            usne[i + 1] = ih
            al[i + 1] = ii
            usnl[i + 1] = ij

    # ---- a cut may only cross an area once; otherwise truncate ------
    split = False
    for i in range(1, n_int + 1):
        if 1 < i < n_int:
            for j in range(1, i):
                if ae[i] == ae[j] and ae[i] > 0:
                    n_int = i
                    split = True
                    break
            if split:
                break

    st.update(n_int=n_int, xi=xi, yi=yi, nsg=nsg, rs=rs, nct=nct,
              rc=rc, al=al, ae=ae, usne=usne, usnl=usnl,
              xcut=xcut, ycut=ycut)
    return split


# ======================================================================
# tie_in_cut  (cuts.f90 tie_in_cut)
# ======================================================================
def _check_tie_in(grid: Grid, xtie: float, ytie: float
                  ) -> Tuple[bool, int]:
    """Return (tie_in, node): whether (xtie,ytie) coincides with an
    existing node and the node number (creating one if not).  Port of
    cuts.f90 ``check_tie_in``."""
    p = _nearest_node(grid, xtie, ytie)
    if (abs(xtie - grid.x[p - 1]) < 1e-5 and
            abs(ytie - grid.y[p - 1]) < 1e-5):
        return True, p
    grid.add_node(xtie, ytie)
    return False, grid.nn


def _update_area(grid: Grid, i_int: int, tie_in_start: bool,
                 nds: int, tie_in_end: bool, nde: int,
                 st: Dict) -> None:
    """Split area ``ae(i_int-1)`` along the cut between intercepts
    ``i_int-1`` and ``i_int`` (cuts.f90 ``update_area``)."""
    k = st["ae"][i_int - 1]
    bn = list(grid.bn[k - 1])
    # convert Python layout (real + wrap-at-end) to Fortran layout
    # (wrap at index 0):  ldum[0]=wrap, ldum[1..nbn]=real nodes
    ldum = [bn[-1]] + list(bn[:-1])
    nbn_old = len(ldum) - 1

    if not tie_in_start:
        _update_area_boundary(grid, k, st["usne"][i_int - 1], nds)
    if not tie_in_end:
        if st["nsg"][i_int - 1] == st["nsg"][i_int]:
            if st["al"][i_int - 1] > 0 and \
                    st["al"][i_int - 1] < st["ae"][i_int - 1]:
                rs1 = 1. - st["rs"][i_int - 1]
                rs2 = 1. - st["rs"][i_int]
            else:
                rs1 = st["rs"][i_int - 1]
                rs2 = st["rs"][i_int]
            if rs1 < rs2:
                _update_area_boundary(grid, k, nds, nde)
            else:
                _update_area_boundary(grid, k, st["usnl"][i_int], nde)
                st["usne"][i_int] = nds
        else:
            _update_area_boundary(grid, k, st["usnl"][i_int], nde)

    # re-read the boundary (it may have grown) to locate nds / nde
    bn = list(grid.bn[k - 1])
    ldum = [bn[-1]] + list(bn[:-1])
    nbn_old = len(ldum) - 1
    nc1 = nc2 = -1
    for i in range(len(ldum)):
        if ldum[i] == nds:
            nc1 = i
        if ldum[i] == nde:
            nc2 = i
    if nc1 < 0 or nc2 < 0:
        return

    area = grid.area + 1                # new area number
    # inherit properties for the new area (the Fortran copies elength
    # (area_in(1)) and marks hole=False / plot_area=True)
    grid.set_area_boundary(
        area, [ldum[0]])                # placeholder, fixed below
    while len(grid.elength) < area:
        grid.elength.append(grid.elength[0] if grid.elength else 200.0)
        grid.y_elength.append(grid.elength[area - 1])
        grid.stretch_factor.append(
            grid.stretch_factor[0] if grid.stretch_factor else 2.0)
        grid.ndrop_rate.append(1)
        grid.hole[area - 1] = False
        grid.plot_area[area - 1] = True

    if (st["nct"][i_int - 1] == st["nct"][i_int] or
            (st["nct"][i_int - 1] == st["nct"][i_int] - 1 and
             abs(st["rc"][i_int - 1] - 1.0) < 1e-37)):
        # ---- no new nodes needed: split the old boundary in two ----
        if nc1 > nc2:
            nc1, nc2 = nc2, nc1
        new_k = [ldum[0]] + ldum[1:nc1 + 1] + ldum[nc2:]
        # trim to real nodes (drop wrap at front); the Fortran keeps
        # the first node as the real start of the list
        real_k = new_k[1:]
        if real_k[0] == real_k[-1] and len(real_k) > 1:
            pass
        grid.bn[k - 1] = real_k[:]
        if real_k[0] != real_k[-1]:
            grid.bn[k - 1].append(real_k[0])
        # new area: nodes from nc1..nc2
        real_a = ldum[nc1:nc2 + 1]
        if real_a[0] != real_a[-1]:
            real_a = real_a + [real_a[0]]
        grid.bn[area - 1] = real_a
    else:
        # ---- new nodes on the cut between the two intercepts -------
        old_nn = grid.nn
        for i in range(st["nct"][i_int - 1] + 1 - 1,
                       st["nct"][i_int]):     # cut nodes to insert
            grid.add_node(st["xcut"][i], st["ycut"][i])
        nn_s = old_nn + 1
        nn_e = grid.nn
        inc = 1
        if nc1 > nc2:
            nc1, nc2 = nc2, nc1
            nn_s, nn_e = nn_e, nn_s
            inc = -1
        new_k = [ldum[0]] + ldum[1:nc1 + 1]
        for i in range(nn_s, nn_e + 1) if inc > 0 else \
                range(nn_s, nn_e - 1, -1):
            new_k.append(i)
        new_k += ldum[nc2:]
        real_k = new_k[1:]
        grid.bn[k - 1] = real_k[:]
        if real_k[0] != real_k[-1]:
            grid.bn[k - 1].append(real_k[0])
        # new area
        real_a = ldum[nc1:nc2 + 1]
        for i in (range(nn_e, nn_s - 1, -1) if inc > 0 else
                  range(nn_e, nn_s + 1)):
            real_a.append(i)
        if real_a[0] != real_a[-1]:
            real_a = real_a + [real_a[0]]
        grid.bn[area - 1] = real_a


def _update_outer_area(grid: Grid, i_int: int, tie_in_start: bool,
                       nds: int, tie_in_end: bool, nde: int,
                       st: Dict) -> None:
    """Same as ``_update_area`` but the cut runs through the outer
    boundary (cuts.f90 ``update_outer_area``) - only the boundary node
    lists change, no area is created."""
    if not tie_in_start:
        _update_outer_boundary(grid, st["usne"][i_int - 1], nds)
    if not tie_in_end:
        if st["nsg"][i_int - 1] == st["nsg"][i_int]:
            if st["al"][i_int - 1] > 0 and \
                    st["al"][i_int - 1] < st["ae"][i_int - 1]:
                rs1 = 1. - st["rs"][i_int - 1]
                rs2 = 1. - st["rs"][i_int]
            else:
                rs1 = st["rs"][i_int - 1]
                rs2 = st["rs"][i_int]
            if rs1 < rs2:
                _update_outer_boundary(grid, nds, nde)
            else:
                _update_outer_boundary(grid, st["usnl"][i_int], nde)
                st["usne"][i_int] = nds
        else:
            _update_outer_boundary(grid, st["usnl"][i_int], nde)


def _tie_in_cut(grid: Grid, st: Dict) -> None:
    """Create/insert nodes along the cut and split the area / outer
    boundaries (cuts.f90 ``tie_in_cut``)."""
    n_int = st["n_int"]
    if n_int <= 0:
        return
    tie_in_start, nds = _check_tie_in(grid, st["xi"][1], st["yi"][1])
    if not tie_in_start:
        if st["al"][1] == 0:
            _update_outer_boundary(grid, st["usne"][1], nds)
        else:
            _update_area_boundary(grid, st["al"][1], st["usnl"][1], nds)
    if n_int >= 2:
        for i in range(2, n_int + 1):
            tie_in_end, nde = _check_tie_in(grid, st["xi"][i], st["yi"][i])
            if st["ae"][i - 1] == 0:
                _update_outer_area(grid, i, tie_in_start, nds,
                                   tie_in_end, nde, st)
            else:
                _update_area(grid, i, tie_in_start, nds,
                             tie_in_end, nde, st)
            tie_in_start = tie_in_end
            nds = nde
    else:
        nde = nds
        tie_in_end = False      # fresh value (Fortran relies on a module var)
    if not tie_in_end:
        if st["ae"][n_int] == 0:
            _update_outer_boundary(grid, st["usnl"][n_int], nde)
        else:
            _update_area_boundary(grid, st["ae"][n_int],
                                  st["usne"][n_int], nde)


# ======================================================================
# add_cut  (cuts.f90 add_cut)
# ======================================================================
def add_cut(grid: Grid, xcut: Sequence[float], ycut: Sequence[float],
            progress=None) -> int:
    """Apply one cut polyline to the grid: split area boundaries along
    the line, adding nodes where the cut crosses the domain.

    ``xcut``/``ycut`` are the parallel coordinates of the cut's
    vertices.  Mirrors ``add_cut`` in cuts.f90 (which loops
    ``calc_segments`` / ``analyze_cut`` / ``tie_in_cut``).

    Returns the number of intercepts processed (0 if the cut did not
    cross the domain).
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    xcut = [float(x) for x in xcut]
    ycut = [float(y) for y in ycut]
    total = 0
    guard = 0
    while True:
        guard += 1
        if guard > 100:
            break
        segs = grid.calc_segments()
        st: Dict = {}
        split = _analyze_cut(grid, segs, xcut, ycut, st)
        if st.get("n_int", 0) > 0:
            _tie_in_cut(grid, st)
            total += st["n_int"]
        if split:
            # truncate the cut after the last valid intercept
            n_int = st["n_int"]
            x1 = st["xi"][n_int]
            y1 = st["yi"][n_int]
            ncut_new = 1
            nx = [x1]
            ny = [y1]
            for jj in range(st["nct"][n_int] + 1, len(xcut) + 1):
                if jj - 1 < len(xcut):
                    nx.append(xcut[jj])
                    ny.append(ycut[jj])
            xcut = nx
            ycut = ny
        else:
            break
    progress(100, f"Applied cut: {total} intercept(s) processed")
    return total


# ======================================================================
# process_gen_file  (cuts.f90 process_gen_file)
# ======================================================================
def gen_cuts_from_file(path: str) -> List[List[int]]:
    """Read a ``.gen`` file and return the cut lines it contains.

    A cut line is an area entry whose first boundary node is ``0`` (the
    FEFLOW addline convention).  Each returned cut is the list of
    1-based node numbers of the line's vertices.
    """
    from .iofmt import _Tokens
    tk = _Tokens(path)
    try:
        tk.title
        nn_in = tk.int()
        area_in = tk.int()
        plan_view = tk.bool()
        tk.flt(); tk.flt(); tk.flt(); tk.flt()      # xmin xmax ymin ymax
        tk.flt()                        # scr_ratio
        tk.flt()                        # segl_user
        for _ in range(nn_in):
            tk.flt(); tk.flt()
        onbn = tk.int()
        for _ in range(onbn + 1):       # obn(0..onbn), wrap at 0
            tk.int()
        tk.int()                        # nbn_max
        cuts = []
        for _ in range(area_in):
            if plan_view:
                tk.flt()                # elength
            else:
                tk.flt(); tk.flt()      # elength, y_elength
            tk.flt()                    # stretch_factor
            tk.int()                    # ndrop_rate
            tk.bool()                   # hole
            nbn = tk.int()
            lst = [tk.int() for _ in range(nbn + 1)]
            if lst and lst[0] == 0:
                cuts.append(lst[1:])
        return cuts
    finally:
        tk.close()


def process_gen_file(grid: Grid, path: str, progress=None) -> int:
    """Split the grid's area boundaries along every cut line contained
    in a ``.gen`` file (cuts.f90 ``process_gen_file``).

    The grid must already hold the nodes and area boundaries read from
    the ``.gen`` (e.g. via :func:`gridbldr.core.iofmt.read_gendat`).
    Any area entries whose boundary starts with node ``0`` are *cut
    lines* (the FEFLOW addline convention) and are first removed from
    the grid's area list; each such cut line is then applied to the
    remaining area boundaries via :func:`add_cut`.

    Returns the total number of intercepts processed.
    """
    if progress is None:
        progress = lambda pct, msg: None   # noqa: E731
    cuts = gen_cuts_from_file(path)
    # drop bogus areas whose first boundary node is 0 (these are cut lines)
    drop = [a for a in range(1, grid.area + 1)
            if grid.bn[a - 1] and grid.bn[a - 1][0] == 0]
    if drop:
        keep = [a for a in range(1, grid.area + 1) if a not in drop]
        # rebuild area tables without the cut entries
        nb = [grid.bn[a - 1] for a in keep]
        holes = [grid.hole[a - 1] for a in keep]
        el = [grid.elength[a - 1] for a in keep]
        ye = [grid.y_elength[a - 1] for a in keep]
        sf = [grid.stretch_factor[a - 1] for a in keep]
        nd = [grid.ndrop_rate[a - 1] for a in keep]
        pa = [grid.plot_area[a - 1] for a in keep]
        grid.bn = [list(b) for b in nb]
        grid.hole = holes
        grid.elength = el
        grid.y_elength = ye
        grid.stretch_factor = sf
        grid.ndrop_rate = nd
        grid.plot_area = pa
    total = 0
    if cuts:
        for cut in cuts:
            xc = []
            yc = []
            valid = True
            for n in cut:
                if not (1 <= n <= grid.nn):
                    valid = False
                    break
                xc.append(grid.x[n - 1])
                yc.append(grid.y[n - 1])
            if not valid or len(xc) < 2:
                continue
            total += add_cut(grid, xc, yc)
    return total


# ======================================================================
# convenience: build a grid from a .gen and apply its cuts
# ======================================================================
def build_with_cuts(path: str, progress=None) -> Grid:
    """Read a ``.gen`` into a grid, apply any cut lines, and return
    the grid.  Convenience used by tests and the GUI."""
    from .iofmt import read_gendat
    grid = read_gendat(path)
    process_gen_file(grid, path, progress=progress)
    return grid
