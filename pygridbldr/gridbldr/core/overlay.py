"""Overlay (``.ovr`` / ``.dig``) support for pygridbldr.

Overlays are digitised line/point features shown on top of the mesh
(e.g. the ``demo/waterloo moraine.ovr`` streams).  The file format is
identical to the native ``.dig`` boundary format:

    title
    plan_view         (T / F)
    xstop ystop       (terminator pair, usually -999. -999.)
    x y               (one list of points ...)
    x y
    xstop ystop       (end of the first list)
    x y               (next list)
    ...
    xstop ystop

The Fortran ``tag_ovr`` adds a third column (0-based list number) so the
tagged file becomes::

    title
    plan_view
    xstop ystop
    x y tag
    ...
    xstop ystop tag
"""
from __future__ import annotations

import os
from typing import List, Optional, Tuple

from .grid import Grid


class Overlay:
    """A set of polyline point-lists read from an ``.ovr`` / ``.dig`` file.

    ``lists[k]`` is the list of ``(x, y)`` points of the k-th polyline
    (k is 0-based, exactly the third-column tag GRID BUILDER writes).
    """

    def __init__(self, name: str = "", plan_view: bool = True,
                 xstop: float = -999.0, ystop: float = -999.0):
        self.name = name
        self.plan_view = plan_view
        self.xstop = xstop
        self.ystop = ystop
        self.lists: List[List[Tuple[float, float]]] = []

    # ------------------------------------------------------------------
    @property
    def nlists(self) -> int:
        return len(self.lists)

    def append(self, points: List[Tuple[float, float]]) -> None:
        self.lists.append([(float(x), float(y)) for x, y in points])

    def bounds(self):
        xs = [x for lst in self.lists for x, _ in lst]
        ys = [y for lst in self.lists for _, y in lst]
        if not xs:
            return (0.0, 0.0, 0.0, 0.0)
        return (min(xs), max(xs), min(ys), max(ys))

    def flattened(self) -> List[Tuple[float, float]]:
        """All points across every list (used by the mouse/graphics)."""
        return [p for lst in self.lists for p in lst]

    # ------------------------------------------------------------------
    def write(self, path: str, tag: bool = False, tagged_lists=None) -> None:
        """Write the overlay to ``path``.

        ``tag``: if True, append a third 0-based list-number column
        (matching the Fortran ``tag_ovr`` output).
        """
        with open(path, "w") as f:
            f.write(self.name + "\n")
            f.write(("T" if self.plan_view else "F") + "\n")
            f.write(f" {self.xstop}  {self.ystop}\n")
            for k, lst in enumerate(self.lists):
                for x, y in lst:
                    if tag:
                        tagv = tagged_lists[k] if tagged_lists is not None \
                            else k
                        f.write(f" {x:.15g}  {y:.15g}  {tagv}\n")
                    else:
                        f.write(f" {x:.15g}  {y:.15g}\n")
                # Fortran tag_ovr: the stop marker carries the current
                # (0-based) list number as its tag column.
                f.write(f" {self.xstop}  {self.ystop}"
                        + (f"  {k}\n" if tag else "\n"))


def read_overlay(path: str) -> Overlay:
    """Read an ``.ovr`` / ``.dig`` overlay file.

    Multiple terminating-stopped point lists are read (the terminator
    pair ends a list; the file then continues with the next list unless
    EOF).  A trailing third ``tag`` column is tolerated so tagged files
    round-trip.
    """
    ovr = Overlay()
    with open(path) as f:
        ovr.name = f.readline().rstrip("\n")
        tok = f.readline().split()
        ovr.plan_view = (tok[0].upper().replace(".", "").startswith("T")
                         if tok else True)
        tok = f.readline().split()
        ovr.xstop, ovr.ystop = (float(t) for t in (tok if len(tok) >= 2
                                                   else (-999.0, -999.0)))
        cur: List[Tuple[float, float]] = []
        for line in f:
            toks = line.split()
            if not toks:
                continue
            if len(toks) < 2:
                continue
            try:
                x, y = float(toks[0]), float(toks[1])
            except ValueError:
                continue
            if abs(x - ovr.xstop) <= 1.0e-5 and abs(y - ovr.ystop) <= 1.0e-5:
                if cur:
                    ovr.append(cur)
                    cur = []
                continue
            cur.append((x, y))
        if cur:
            ovr.append(cur)
    return ovr


def write_dig_from_overlay(ovr: Overlay, path: str) -> None:
    """Write an overlay in the plain (untagged) ``.dig`` layout."""
    ovr.write(path, tag=False)


def read_ovr_to_grid(path: str, grid: Optional[Grid] = None) -> Grid:
    """Read an overlay's outer boundary as a grid (like ``read_dig``)."""
    ovr = read_overlay(path)
    grid = grid or Grid()
    grid.title[0] = ovr.name
    grid.plan_view = ovr.plan_view
    if ovr.lists:
        nodes = []
        for x, y in ovr.lists[0]:
            dup = False
            for k, (xn, yn) in enumerate(zip(grid.x, grid.y), start=1):
                if abs(xn - x) <= 1.0e-20 and abs(yn - y) <= 1.0e-20:
                    nodes.append(k)
                    dup = True
                    break
            if not dup:
                nodes.append(grid.add_node(x, y))
        grid.set_outer_boundary(nodes)
        grid.set_area_boundary(1, nodes)
    return grid
