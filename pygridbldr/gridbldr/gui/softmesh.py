"""Software (QPainter) 2D mesh-view widget for pygridbldr.

This is the fallback used when no usable OpenGL context is available.
It deliberately exposes the *same public API* as the OpenGL-backed
:class:`gridbldr.gui.meshwidget.MeshWidget` (signals, flags and
methods) so the rest of the application does not care which backend
is active:

* ``elementSelected`` / ``nodeSelected`` / ``mouseMoved`` /
  ``viewChanged`` signals
* ``set_grid`` / ``grid`` / ``fit_view`` / ``zoom`` /
  ``clear_selection`` / ``delete_selected_elements`` /
  ``mark_dirty`` / ``_rebuild`` / ``widget_to_world``
* the same presentation flags (``show_elements``, ``show_edges``,
  ``show_nodes``, ``show_area_boundaries``, ``show_obn``,
  ``color_by_area``, ``elem_color``, ``node_size_px``)

Rendering is plain CPU drawing with ``QPainter`` (no GPU required).
Picking is performed geometrically (point-in-triangle / nearest node)
instead of OpenGL color-buffer picking.
"""

from __future__ import annotations

import math

from PyQt5.QtCore import Qt, pyqtSignal, QPoint, QPointF, QRectF
from PyQt5.QtGui import (
    QColor, QPainter, QPainterPath, QPolygonF, QPen, QBrush,
)
from PyQt5.QtWidgets import QWidget

from ..core.grid import Grid

from .meshwidget import (
    AREA_COLORS,
    AREA_EDGE,
    _BG,
    ELEM_LINE,
    NODE_COLOR,
    OBN_COLOR,
    PICK_NODE_COLOR,
    SELECT_FILL,
    SELECT_LINE,
)

_RUBBER_FILL = (0.47, 0.71, 1.0, 0.22)
_RUBBER_LINE = (0.47, 0.71, 1.0, 0.78)


def _qcolor(rgb, alpha=255):
    r, g, b = (rgb[0], rgb[1], rgb[2])
    return QColor(int(r * 255), int(g * 255), int(b * 255), int(alpha))


def _point_in_triangle(px, py, ax, ay, bx, by, cx, cy):
    """Barycentric-style sign test (orientation independent)."""

    def _sign(x1, y1, x2, y2, x3, y3):
        return (x1 - x3) * (y2 - y3) - (x2 - x3) * (y1 - y3)

    d1 = _sign(px, py, ax, ay, bx, by)
    d2 = _sign(px, py, bx, by, cx, cy)
    d3 = _sign(px, py, cx, cy, ax, ay)
    has_neg = (d1 < 0.0) or (d2 < 0.0) or (d3 < 0.0)
    has_pos = (d1 > 0.0) or (d2 > 0.0) or (d3 > 0.0)
    return not (has_neg and has_pos)


class SoftMeshWidget(QWidget):
    """CPU-rendered 2D view for a :class:`Grid` (OpenGL fallback)."""

    elementSelected = pyqtSignal(list)          # list of element indices
    nodeSelected = pyqtSignal(list)             # list of node indices
    mouseMoved = pyqtSignal(float, float)       # 2D coordinates
    viewChanged = pyqtSignal()

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setFocusPolicy(Qt.StrongFocus)
        self.setMouseTracking(True)

        self._grid = None

        # camera (world -> view) -------------------------------------
        self._scale = 1.0
        self._offset = QPointF(0.0, 0.0)      # top-left of view in world units
        self._view = QRectF(0, 0, 1, 1)

        # interaction state -------------------------------------------
        self._panning = False
        self._picking = False
        self._rubber = None                 # QRect in widget pixels
        self._last_pan = QPoint(0, 0)

        # selection ----------------------------------------------------
        self._sel_elems = set()
        self._sel_nodes = set()

        self._dirty = True

        # presentation flags ------------------------------------------
        self.show_elements = True
        self.show_edges = True
        self.show_nodes = True
        self.show_area_boundaries = True
        self.show_obn = True
        self.color_by_area = True
        self.elem_color = (0.55, 0.65, 0.75)
        self.node_size_px = 7.0

    # ==================================================================
    # public API (mirrors MeshWidget)
    # ==================================================================
    def set_grid(self, grid: Grid):
        """Attach a mesh.  Rebuilds geometry buffers."""
        self._grid = grid
        self.clear_selection()
        self._rebuild()
        self.fit_view()
        self.update()

    def grid(self):
        return self._grid

    def set_selected_elements(self, indices):
        self._sel_elems = set(int(i) for i in indices)
        self.elementSelected.emit(sorted(self._sel_elems))
        self._rebuild()
        self.update()

    def set_selected_nodes(self, indices):
        self._sel_nodes = set(int(i) for i in indices)
        self.nodeSelected.emit(sorted(self._sel_nodes))
        self._rebuild()
        self.update()

    def selected_elements(self):
        return sorted(self._sel_elems)

    def selected_nodes(self):
        return sorted(self._sel_nodes)

    def clear_selection(self):
        self._sel_elems.clear()
        self._sel_nodes.clear()
        self.elementSelected.emit([])
        self.nodeSelected.emit([])
        self.update()

    def delete_selected_elements(self):
        """Remove the currently selected elements from the mesh."""
        if not self._grid or not self._sel_elems:
            return
        keep = [i for i in range(self._grid.ne) if i not in self._sel_elems]
        self._grid.in_ = [self._grid.in_[i] for i in keep]
        self._grid.el_area = [self._grid.el_area[i] for i in keep]
        self._grid.eprop = [self._grid.eprop[i] for i in keep]
        self._sel_elems.clear()
        self._rebuild()
        self.elementSelected.emit([])
        self.update()

    def mark_dirty(self):
        self._dirty = True

    def _rebuild(self):
        """Rebuild render state (software backend repaints directly from
        the grid, so this only schedules a redraw)."""
        self._dirty = True
        self.update()

    def fit_view(self):
        if not self._grid or self._grid.nn == 0:
            self._scale = 1.0
            self._offset = QPointF(0, 0)
            return
        w = max(self._grid.xmax - self._grid.xmin, 1e-9)
        h = max(self._grid.ymax - self._grid.ymin, 1e-9)
        m = 0.05 * max(w, h)
        w += 2 * m
        h += 2 * m
        if self.width() > 0 and self.height() > 0:
            s = min(self.width() / w, self.height() / h)
        else:
            s = 1.0
        self._scale = max(s, 1e-12)
        self._offset = QPointF(self._grid.xmin - m,
                               self._grid.ymin - m)
        self._update_view()
        self.viewChanged.emit()
        self.update()

    def zoom(self, factor):
        self._scale *= factor
        if self._scale < 1e-12:
            self._scale = 1e-12
        self._update_view()
        self.viewChanged.emit()
        self.update()

    # ==================================================================
    # coordinate conversion
    # ==================================================================
    def _update_view(self):
        if self.width() <= 0 or self.height() <= 0:
            return
        w = self.width() / self._scale
        h = self.height() / self._scale
        self._view = QRectF(self._offset.x(), self._offset.y(), w, h)

    def widget_to_world(self, x, y):
        """Convert a widget pixel position to world coordinates."""
        vx = x / self._scale + self._offset.x()
        # Qt y is top-down, world y is bottom-up
        vy = (self.height() - y) / self._scale + self._offset.y()
        return vx, vy

    def _world_to_widget(self, x, y):
        sx = (x - self._offset.x()) * self._scale
        sy = self.height() - (y - self._offset.y()) * self._scale
        return sx, sy

    # ==================================================================
    # painting
    # ==================================================================
    def paintEvent(self, e):
        painter = QPainter(self)
        try:
            self._draw(painter)
        finally:
            painter.end()

    def _draw(self, p: QPainter):
        w = max(self.width(), 1)
        h = max(self.height(), 1)
        p.fillRect(0, 0, w, h, _qcolor(_BG))

        if not self._grid or self._grid.nn == 0:
            return

        self._update_view()
        g = self._grid

        # antialiasing is expensive for large meshes; disable it then
        aa = g.ne < 50000
        p.setRenderHint(QPainter.Antialiasing, aa)
        p.setRenderHint(QPainter.TextAntialiasing, aa)

        # --------------------------------------------------------------
        # element triangles (screen space) -----------------------------
        polys = []
        if g.ne:
            for i in range(g.ne):
                n1, n2, n3 = g.in_[i]
                poly = QPolygonF()
                for n in (n1, n2, n3):
                    sx, sy = self._world_to_widget(g.x[n - 1], g.y[n - 1])
                    poly.append(QPointF(sx, sy))
                polys.append(poly)

            if self.show_elements and g.ne:
                if self.color_by_area:
                    # group triangles per area for per-area colouring
                    paths = {}
                    edge_paths = {}
                    for i, poly in enumerate(polys):
                        ea = g.el_area[i] if g.el_area else 1
                        ea = max(int(ea), 1)
                        paths.setdefault(ea, QPainterPath()).addPolygon(poly)
                        if self.show_edges:
                            edge_paths.setdefault(
                                ea, QPainterPath()).addPolygon(poly)
                    for a, path in paths.items():
                        c = AREA_COLORS[(a - 1) % len(AREA_COLORS)]
                        p.fillPath(path, QBrush(_qcolor(c)))
                    if self.show_edges:
                        pen = QPen(_qcolor(ELEM_LINE))
                        pen.setWidthF(1.0)
                        p.setPen(pen)
                        p.setBrush(Qt.NoBrush)
                        for a, path in edge_paths.items():
                            p.drawPath(path)
                else:
                    path = QPainterPath()
                    for poly in polys:
                        path.addPolygon(poly)
                    p.fillPath(path, QBrush(_qcolor(self.elem_color)))
                    if self.show_edges:
                        pen = QPen(_qcolor(ELEM_LINE))
                        pen.setWidthF(1.0)
                        p.setPen(pen)
                        p.setBrush(Qt.NoBrush)
                        p.drawPath(path)

            # selected-element overlay --------------------------------
            if self._sel_elems:
                spath = QPainterPath()
                for i in sorted(self._sel_elems):
                    if 0 <= i < len(polys):
                        spath.addPolygon(polys[i])
                p.fillPath(spath, QBrush(_qcolor(SELECT_FILL, 114)))
                pen = QPen(_qcolor(SELECT_LINE))
                pen.setWidthF(1.2)
                p.setPen(pen)
                p.setBrush(Qt.NoBrush)
                p.drawPath(spath)

        # --------------------------------------------------------------
        # area boundary polylines --------------------------------------
        if self.show_area_boundaries:
            path = QPainterPath()
            for a in range(1, g.area + 1):
                if len(g.bn) < a or len(g.bn[a - 1]) < 2:
                    continue
                bn = g.bn[a - 1]
                for k in range(len(bn) - 1):
                    n1, n2 = bn[k], bn[k + 1]
                    if n1 == 0 or n2 == 0:
                        continue
                    x1, y1 = self._world_to_widget(g.x[n1 - 1], g.y[n1 - 1])
                    x2, y2 = self._world_to_widget(g.x[n2 - 1], g.y[n2 - 1])
                    path.moveTo(x1, y1)
                    path.lineTo(x2, y2)
            pen = QPen(_qcolor(AREA_EDGE, 230))
            pen.setWidthF(1.2)
            p.setPen(pen)
            p.setBrush(Qt.NoBrush)
            p.drawPath(path)

        # --------------------------------------------------------------
        # outer boundary -------------------------------------------------
        if self.show_obn and g.obn and len(g.obn) > 1:
            path = QPainterPath()
            for k in range(len(g.obn) - 1):
                n1, n2 = g.obn[k], g.obn[k + 1]
                if n1 and n2:
                    x1, y1 = self._world_to_widget(g.x[n1 - 1], g.y[n1 - 1])
                    x2, y2 = self._world_to_widget(g.x[n2 - 1], g.y[n2 - 1])
                    path.moveTo(x1, y1)
                    path.lineTo(x2, y2)
            pen = QPen(_qcolor(OBN_COLOR))
            pen.setWidthF(1.2)
            p.setPen(pen)
            p.setBrush(Qt.NoBrush)
            p.drawPath(path)

        # --------------------------------------------------------------
        # nodes (square markers) ------------------------------------------
        if self.show_nodes and g.nn:
            half = 0.5 * self.node_size_px
            npath = QPainterPath()
            spath = QPainterPath()
            for i in range(g.nn):
                sx, sy = self._world_to_widget(g.x[i], g.y[i])
                rect = QRectF(sx - half, sy - half,
                              self.node_size_px, self.node_size_px)
                if (i + 1) in self._sel_nodes:
                    spath.addRect(rect)
                else:
                    npath.addRect(rect)
            p.setPen(Qt.NoPen)
            if not npath.isEmpty():
                p.fillPath(npath, QBrush(_qcolor(NODE_COLOR)))
            if not spath.isEmpty():
                p.fillPath(spath, QBrush(_qcolor(PICK_NODE_COLOR)))

        # --------------------------------------------------------------
        # rubber band selection ------------------------------------------
        if self._rubber is not None:
            r = self._rubber
            p.fillRect(r, QBrush(_qcolor(_RUBBER_FILL, int(_RUBBER_FILL[3] * 255))))
            pen = QPen(_qcolor(_RUBBER_LINE, int(_RUBBER_LINE[3] * 255)))
            pen.setWidthF(1.0)
            p.setPen(pen)
            p.setBrush(Qt.NoBrush)
            p.drawRect(r)

    # ==================================================================
    # picking (geometric, no OpenGL needed)
    # ==================================================================
    def pick_at(self, x, y):
        """Return (kind, ids) at widget position (x, y).

        kind is 'element' or 'node' (or None).
        """
        if not self._grid:
            return None, []

        if self._grid.ne:
            wx, wy = self.widget_to_world(x, y)
            g = self._grid
            for i in range(g.ne):
                a, b, c = g.in_[i]
                if _point_in_triangle(
                        wx, wy,
                        g.x[a - 1], g.y[a - 1],
                        g.x[b - 1], g.y[b - 1],
                        g.x[c - 1], g.y[c - 1]):
                    return "element", [i]

        return self._pick_node(x, y)

    def _pick_node(self, x, y):
        if not self._grid or self._grid.nn == 0:
            return None, []
        wx, wy = self.widget_to_world(x, y)
        tol = self.node_size_px / self._scale + 4.0 / self._scale
        best, bestd = -1, 1e18
        xs = self._grid.x
        ys = self._grid.y
        n = len(xs)
        for i in range(n):
            dx = xs[i] - wx
            dy = ys[i] - wy
            d = dx * dx + dy * dy
            if d < bestd:
                bestd = d
                best = i
        if best >= 0 and math.sqrt(bestd) <= tol:
            return "node", [best]
        return None, []

    # ==================================================================
    # mouse / keyboard interaction
    # ==================================================================
    def mousePressEvent(self, e):
        if not self._grid:
            return
        if e.button() == Qt.LeftButton:
            self._picking = True
            # always keep _rubber as a QRectF -- a bare QPoint would crash
            # the paint pass (fillRect/drawRect) if it fires before the
            # first mouse-move updates the rectangle.
            pos = QPointF(e.pos())
            self._rubber = QRectF(pos, pos)
        elif e.button() == Qt.RightButton:
            kind, ids = self.pick_at(e.pos().x(), e.pos().y())
            if kind == "node" and ids:
                if e.modifiers() & Qt.ControlModifier:
                    self._sel_nodes ^= set(ids)
                else:
                    self._sel_nodes = set(ids)
                self.nodeSelected.emit(sorted(self._sel_nodes))
                self._rebuild()
                self.update()
            else:
                self._panning = True
                self._last_pan = e.pos()
        e.accept()

    def mouseMoveEvent(self, e):
        if self._grid:
            wx, wy = self.widget_to_world(e.pos().x(), e.pos().y())
            self.mouseMoved.emit(wx, wy)

        if self._panning:
            delta = e.pos() - self._last_pan
            self._last_pan = e.pos()
            self._offset -= QPointF(delta.x() / self._scale,
                                    -delta.y() / self._scale)
            self._update_view()
            self.viewChanged.emit()
            self.update()
        elif self._picking and self._rubber is not None:
            self._rubber = QRectF(self._rubber.topLeft(),
                                  QPointF(e.pos())).normalized()
            self.update()
        e.accept()

    def mouseReleaseEvent(self, e):
        if e.button() == Qt.LeftButton and self._picking:
            self._picking = False
            rubber = self._rubber
            self._rubber = None
            if rubber is not None and rubber.width() < 3 and rubber.height() < 3:
                # click -- element pick
                cx = rubber.center().x()
                cy = rubber.center().y()
                kind, ids = self.pick_at(cx, cy)
                if kind == "element" and ids:
                    if e.modifiers() & Qt.ControlModifier:
                        self._sel_elems ^= set(ids)
                    else:
                        self._sel_elems = set(ids)
                    self.elementSelected.emit(sorted(self._sel_elems))
                elif kind == "node" and ids:
                    if e.modifiers() & Qt.ControlModifier:
                        self._sel_nodes ^= set(ids)
                    else:
                        self._sel_nodes = set(ids)
                    self.nodeSelected.emit(sorted(self._sel_nodes))
            else:
                # rubber-band -- select all elements intersecting the rect
                self._select_in_rect(rubber,
                                     e.modifiers() & Qt.ControlModifier)
                self.elementSelected.emit(sorted(self._sel_elems))
            self._rebuild()
            self.update()
        elif e.button() == Qt.RightButton:
            self._panning = False
        e.accept()

    def _select_in_rect(self, rect, toggle):
        """Select elements intersecting a world-space rectangle."""
        if not self._grid or rect is None:
            return
        w = rect.width() / self._scale
        h = rect.height() / self._scale
        x0 = self._offset.x() + rect.x() / self._scale
        # Qt y top-down; world y bottom-up
        y_top = (self.height() - rect.y()) / self._scale + self._offset.y()
        y_bot = y_top - h
        x1 = x0 + w
        y1 = y_top

        newsel = set()
        xs = self._grid.x
        ys = self._grid.y
        for i, (a, b, c) in enumerate(self._grid.in_):
            ax, ay = xs[a - 1], ys[a - 1]
            bx, by = xs[b - 1], ys[b - 1]
            cx, cy = xs[c - 1], ys[c - 1]
            if (min(ax, bx, cx) <= x1 and max(ax, bx, cx) >= x0 and
                    min(ay, by, cy) <= y1 and max(ay, by, cy) >= y_bot):
                newsel.add(i)
        if toggle:
            self._sel_elems.symmetric_difference_update(newsel)
        else:
            self._sel_elems = newsel

    def wheelEvent(self, e):
        delta = e.angleDelta().y()
        if delta == 0:
            return
        factor = 1.1 if delta > 0 else 1.0 / 1.1
        # zoom about the cursor
        wx, wy = self.widget_to_world(e.pos().x(), e.pos().y())
        self._scale *= factor
        if self._scale < 1e-12:
            self._scale = 1e-12
        self._offset = QPointF(wx - (wx - self._offset.x()) / factor * 1.0,
                               wy - (wy - self._offset.y()) / factor * 1.0)
        self._update_view()
        self.viewChanged.emit()
        self.update()
        e.accept()

    def keyPressEvent(self, e):
        if e.key() == Qt.Key_F:
            self.fit_view()
        elif e.key() in (Qt.Key_Delete, Qt.Key_Backspace):
            self.delete_selected_elements()
        e.accept()
