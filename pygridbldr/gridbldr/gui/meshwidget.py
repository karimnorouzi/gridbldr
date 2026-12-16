"""OpenGL mesh-view widget for pygridbldr.

Rendering is 2D.  The view is an orthographic projection over the
x/y node coordinates, so there is no 3D projection at all -- the "3D"
part is only the OpenGL pipeline used for drawing.

Drawing
-------
* elements : filled triangles (one colour per area, or a single
  user-selected colour)
* element edges : thin lines
* boundary nodes : small squares
* area boundary polylines : coloured loops
* outer boundary : a magenta loop

Selection
---------
Click (or drag a rubber band) selects mesh elements; Ctrl-click
toggles.  Node selection is performed with a right-click.  Element
picking uses OpenGL **color-buffer picking**: every candidate is drawn
with a unique RGB id into an off-screen framebuffer and the value under
the cursor is read back, which is fast even for large meshes.
"""

from __future__ import annotations

import math

import numpy as np

from PyQt5.QtCore import Qt, pyqtSignal, QPoint, QPointF, QRectF
from PyQt5.QtGui import (
    QOpenGLShaderProgram,
    QOpenGLShader,
    QOpenGLBuffer,
    QOpenGLVertexArrayObject,
    QOpenGLContext,
    QOpenGLFramebufferObject,
    QOpenGLFramebufferObjectFormat,
    QMatrix4x4,
    QOffscreenSurface,
)
from PyQt5.QtWidgets import QOpenGLWidget

from ..core.grid import Grid

# ----------------------------------------------------------------------
# colours
# ----------------------------------------------------------------------
AREA_COLORS = [
    (0.55, 0.78, 0.95),
    (0.78, 0.93, 0.66),
    (0.98, 0.85, 0.58),
    (0.92, 0.68, 0.78),
    (0.68, 0.80, 0.93),
    (0.93, 0.88, 0.66),
    (0.72, 0.85, 0.75),
    (0.90, 0.75, 0.60),
    (0.75, 0.72, 0.90),
    (0.88, 0.78, 0.85),
]

_BG = (0.11, 0.11, 0.13)

ELEM_LINE = (0.32, 0.33, 0.36)
SELECT_FILL = (1.00, 0.42, 0.14)
SELECT_LINE = (1.00, 0.78, 0.30)
NODE_COLOR = (0.94, 0.94, 0.90)
NODE_INNER = (0.55, 0.55, 0.60)
OBN_COLOR = (0.95, 0.35, 0.85)
AREA_EDGE = (0.10, 0.70, 0.95)
PICK_NODE_COLOR = (0.30, 0.75, 1.0)
PICK_HOVER = (1.00, 0.85, 0.30)

_GL_FLOAT = 0x1406
_GL_TRIANGLES = 0x0004
_GL_LINES = 0x0001
_GL_RGBA = 0x1908
_GL_UNSIGNED_BYTE = 0x1401


def opengl_available() -> bool:
    """Definitive probe of whether the OpenGL backend can be used.

    Tries to actually create a context on an off-screen surface and to
    compile/link the mesh shaders.  If any step fails (no GPU, missing
    driver, headless server, broken GLSL support) ``False`` is
    returned so callers can fall back to software rendering.
    """
    try:
        if not QOpenGLContext.supportsOpenGL():
            return False
        ctx = QOpenGLContext()
        if not ctx.create():
            return False
        surface = QOffscreenSurface()
        surface.setFormat(ctx.format())
        surface.create()
        if not surface.isValid():
            return False
        if not ctx.makeCurrent(surface):
            return False
        try:
            prog = QOpenGLShaderProgram()
            return bool(
                prog.addShaderFromSourceCode(QOpenGLShader.Vertex,
                                             _VERT_SRC)
                and prog.addShaderFromSourceCode(QOpenGLShader.Fragment,
                                                 _FRAG_SRC)
                and prog.link())
        finally:
            ctx.doneCurrent()
    except Exception:                    # noqa: BLE001
        return False


def create_mesh_view(parent=None):
    """Return ``(backend, widget)`` for the mesh view.

    ``backend`` is ``"gl"`` (OpenGL :class:`MeshWidget`) when a usable
    OpenGL context is available, otherwise ``"soft"`` (the CPU-rendered
    :class:`SoftMeshWidget` from :mod:`.softmesh`).
    """
    from .softmesh import SoftMeshWidget

    if opengl_available():
        try:
            return "gl", MeshWidget(parent)
        except Exception:                # noqa: BLE001
            pass
    return "soft", SoftMeshWidget(parent)


def _color_to_id(r, g, b):
    """Map float-triplet read from the pick buffer to an integer id."""
    return (int(r * 255) << 16) | (int(g * 255) << 8) | int(b * 255)


def _id_to_color(i):
    """Unique RGB (0..1) for an integer id."""
    r = (i >> 16) & 0xFF
    g = (i >> 8) & 0xFF
    b = i & 0xFF
    return (r / 255.0, g / 255.0, b / 255.0)


_VERT_SRC = """
#version 330 core
layout(location = 0) in vec2 pos;
layout(location = 1) in vec4 col;
uniform mat4 mvp;
out vec4 v_col;
void main() {
    v_col = col;
    gl_Position = mvp * vec4(pos, 0.0, 1.0);
}
"""

_FRAG_SRC = """
#version 330 core
in vec4 v_col;
out vec4 frag;
void main() {
    frag = v_col;
}
"""


class _Batch:
    """A VAO/VBO batch of (pos, rgba)."""

    def __init__(self, primitive, program):
        self.primitive = primitive
        self.program = program
        self.vao = QOpenGLVertexArrayObject()
        self.vbo = QOpenGLBuffer(QOpenGLBuffer.VertexBuffer)
        self._count = 0

    def create(self):
        self.vao.create()
        self.vbo.create()

    def upload(self, pos, col):
        """Upload numpy arrays pos (N,2) and col (N,4)."""
        self._count = pos.shape[0]
        if self._count == 0:
            return
        self.vbo.bind()
        # interleave
        data = np.empty((self._count, 6), dtype=np.float32)
        data[:, 0:2] = pos
        data[:, 2:6] = col
        self.vbo.allocate(data.tobytes(), data.nbytes)
        self.program.bind()
        self.vao.bind()
        stride = 6 * 4
        # VBO is still bound here: the VAO records these bindings.
        self.program.enableAttributeArray(0)
        self.program.setAttributeBuffer(0, _GL_FLOAT, 0, 2, stride)
        self.program.enableAttributeArray(1)
        self.program.setAttributeBuffer(1, _GL_FLOAT, 2 * 4, 4, stride)
        self.vao.release()
        self.program.release()
        self.vbo.release()

    def draw(self, mvp, gl):
        if self._count == 0:
            return
        self.program.bind()
        self.program.setUniformValue("mvp", mvp)
        self.vao.bind()
        gl.glDrawArrays(self.primitive, 0, self._count)
        self.vao.release()
        self.program.release()

    def release(self):
        self.vbo.destroy()
        self.vao.destroy()


class MeshWidget(QOpenGLWidget):
    """OpenGL-backended 2D view for a :class:`Grid`."""

    # ------------------------------------------------------------------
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

        # GL objects ---------------------------------------------------
        self._prog = None
        self._batches = {}
        self._gl = None
        self._fbo = None
        self._framebuffer_ready = False
        self._id_vbo = None
        self._id_vao = None
        self._id_count = 0

        self._background = _BG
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
    # public API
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

    # ==================================================================
    # OpenGL lifecycle
    # ==================================================================
    def initializeGL(self):
        ctx = QOpenGLContext.currentContext()
        if ctx is None:
            raise RuntimeError("no current OpenGL context")
        vf = ctx.versionFunctions()
        if vf is None:
            raise RuntimeError("QOpenGLContext.versionFunctions() returned "
                               "None")
        self._gl = vf
        gl = self._gl

        gl.glClearColor(*self._background, 1.0)
        gl.glEnable(gl.GL_BLEND)
        gl.glBlendFunc(gl.GL_SRC_ALPHA, gl.GL_ONE_MINUS_SRC_ALPHA)
        gl.glDisable(gl.GL_DEPTH_TEST)

        self._prog = QOpenGLShaderProgram()
        if not self._prog.addShaderFromSourceCode(
                QOpenGLShader.Vertex, _VERT_SRC) or \
           not self._prog.addShaderFromSourceCode(
                QOpenGLShader.Fragment, _FRAG_SRC) or \
           not self._prog.link():
            raise RuntimeError("mesh shaders failed: " + self._prog.log())

        for name, prim in (("elements", _GL_TRIANGLES),
                           ("edges", _GL_LINES),
                           ("picked", _GL_TRIANGLES),
                           ("boundaries", _GL_LINES),
                           ("obn", _GL_LINES),
                           ("nodes", _GL_TRIANGLES)):
            b = _Batch(prim, self._prog)
            b.create()
            self._batches[name] = b

        self._id_vbo = QOpenGLBuffer(QOpenGLBuffer.VertexBuffer)
        self._id_vbo.create()
        self._id_vao = QOpenGLVertexArrayObject()
        self._id_vao.create()

        self._framebuffer_ready = False
        self._rebuild()

    def paintGL(self):
        gl = self._gl
        gl.glClearColor(*self._background, 1.0)
        gl.glClear(gl.GL_COLOR_BUFFER_BIT)

        if not self._grid or self._grid.nn == 0:
            return

        self._update_view()
        mvp = self._model_view_proj()

        if self.show_elements:
            self._batches["elements"].draw(mvp, gl)
        if self.show_edges and self.show_elements:
            self._batches["edges"].draw(mvp, gl)
        if self._sel_elems:
            self._batches["picked"].draw(mvp, gl)
        if self.show_area_boundaries:
            self._batches["boundaries"].draw(mvp, gl)
        if self.show_obn and self._grid.obn:
            self._batches["obn"].draw(mvp, gl)
        if self.show_nodes:
            self._batches["nodes"].draw(mvp, gl)

    def resizeGL(self, w, h):
        self._framebuffer_ready = False
        self._update_view()
        self.viewChanged.emit()

    # ==================================================================
    # buffer building
    # ==================================================================
    def _model_view_proj(self):
        """2D orthographic model-view-projection matrix."""
        m = QMatrix4x4()
        if self._view.width() > 0 and self._view.height() > 0:
            m.ortho(self._view.left(), self._view.right(),
                    self._view.bottom(), self._view.top(),
                    -1.0, 1.0)
        return m

    def _empty(self):
        return (np.zeros((0, 2), np.float32),
                np.zeros((0, 4), np.float32))

    def _elem_verts(self, elems):
        """Interleaved vertex positions for the given element indices."""
        if not elems:
            return np.zeros((0, 2), np.float32)
        faces = np.asarray([self._grid.in_[i] for i in elems],
                           dtype=np.int64).reshape(-1)
        px = np.asarray(self._grid.x, np.float64)[faces - 1]
        py = np.asarray(self._grid.y, np.float64)[faces - 1]
        return np.column_stack([px, py]).astype(np.float32), len(elems)

    def _rebuild(self):
        """(Re)generate all vertex buffers from the grid."""
        if self._grid is None or self._prog is None:
            return
        g = self._grid
        area_cols = [AREA_COLORS[i % len(AREA_COLORS)]
                     for i in range(max(g.area, 1))]
        # ------------------------------------------------------------------
        # elements ----------------------------------------------------------
        if g.ne:
            faces = np.asarray(g.in_, dtype=np.int64).reshape(-1)
            x = np.asarray(g.x, dtype=np.float64)
            y = np.asarray(g.y, dtype=np.float64)
            vx = x[faces - 1]
            vy = y[faces - 1]
            pos = np.column_stack([vx, vy])
            rgb = np.zeros((len(faces), 3), dtype=np.float64)
            ea = np.asarray(g.el_area, dtype=np.int64)
            for a in range(1, g.area + 1):
                if a > len(g.plot_area) or g.plot_area[a - 1]:
                    rows = np.where(ea == a)[0]
                    if len(rows) == 0:
                        continue
                    c = area_cols[(a - 1) % len(area_cols)]
                    rgb[rows * 3] = c
                    rgb[rows * 3 + 1] = c
                    rgb[rows * 3 + 2] = c
            if not self.color_by_area:
                rgb[:] = self.elem_color
            col = np.column_stack([rgb, np.ones(len(faces))])
            self._batches["elements"].upload(
                pos.astype(np.float32), col.astype(np.float32))
            # edges same positions, single colour
            lc = (*ELEM_LINE, 1.0)
            ecol = np.tile(lc, (len(faces), 1))
            self._batches["edges"].upload(
                pos.astype(np.float32), ecol.astype(np.float32))
        else:
            epos, ecol = self._empty()
            self._batches["elements"].upload(epos, ecol)
            self._batches["edges"].upload(epos, ecol)

        # selected elements overlay ------------------------------------
        if self._sel_elems:
            px = np.zeros((len(self._sel_elems) * 3, 2), np.float32)
            pc = np.zeros((len(self._sel_elems) * 3, 4), np.float32)
            k = 0
            for i in sorted(self._sel_elems):
                a, b, c = g.in_[i]
                px[k] = (g.x[a - 1], g.y[a - 1])
                px[k + 1] = (g.x[b - 1], g.y[b - 1])
                px[k + 2] = (g.x[c - 1], g.y[c - 1])
                for j in range(3):
                    pc[k + j] = (*SELECT_FILL, 0.45)
                k += 3
            self._batches["picked"].upload(px, pc)
        else:
            epos, ecol = self._empty()
            self._batches["picked"].upload(epos, ecol)

        # area boundary polylines --------------------------------------
        bpos = []
        bcol = []
        for a in range(1, g.area + 1):
            if len(g.bn) < a or len(g.bn[a - 1]) < 2:
                continue
            bn = g.bn[a - 1]
            c = AREA_EDGE
            for k in range(len(bn) - 1):
                n1, n2 = bn[k], bn[k + 1]
                if n1 == 0 or n2 == 0:
                    continue
                bpos.append((g.x[n1 - 1], g.y[n1 - 1]))
                bpos.append((g.x[n2 - 1], g.y[n2 - 1]))
                bcol.append((*c, 0.9))
                bcol.append((*c, 0.9))
        self._batches["boundaries"].upload(
            np.asarray(bpos, np.float32) if bpos else self._empty()[0],
            np.asarray(bcol, np.float32) if bcol else self._empty()[1])

        # outer boundary --------------------------------------------------
        if g.obn and len(g.obn) > 1:
            op = []
            oc = []
            for k in range(len(g.obn) - 1):
                n1, n2 = g.obn[k], g.obn[k + 1]
                if n1 and n2:
                    op.append((g.x[n1 - 1], g.y[n1 - 1]))
                    op.append((g.x[n2 - 1], g.y[n2 - 1]))
                    oc.append((*OBN_COLOR, 1.0))
                    oc.append((*OBN_COLOR, 1.0))
            self._batches["obn"].upload(
                np.asarray(op, np.float32),
                np.asarray(oc, np.float32))
        else:
            epos, ecol = self._empty()
            self._batches["obn"].upload(epos, ecol)

        # nodes (square markers) ------------------------------------------
        if g.nn:
            nx = np.asarray(g.x, np.float64)
            ny = np.asarray(g.y, np.float64)
            # marker size in world units ~ node_size_px on screen
            half = 0.0
            if self._scale > 0:
                half = 0.5 * self.node_size_px / self._scale
            base = np.array([
                [-1, -1], [1, -1], [1, 1],
                [-1, -1], [1, 1], [-1, 1],
            ], dtype=np.float32) * half
            npos = np.zeros((g.nn * 6, 2), np.float32)
            ncol = np.zeros((g.nn * 6, 4), np.float32)
            for i in range(g.nn):
                npos[i * 6:(i + 1) * 6] = base + (nx[i], ny[i])
                c = PICK_NODE_COLOR if (i + 1) in self._sel_nodes else NODE_COLOR
                ncol[i * 6:(i + 1) * 6] = (*c, 1.0)
            self._batches["nodes"].upload(npos, ncol)
        else:
            epos, ecol = self._empty()
            self._batches["nodes"].upload(epos, ecol)

    # ==================================================================
    # picking
    # ==================================================================
    def _ensure_fbo(self):
        if self._framebuffer_ready and self._fbo is not None:
            return self._fbo
        fmt = QOpenGLFramebufferObjectFormat()
        fmt.setAttachment(QOpenGLFramebufferObject.CombinedDepthStencil)
        self._fbo = QOpenGLFramebufferObject(self.width(), self.height(), fmt)
        self._framebuffer_ready = True
        return self._fbo

    def pick_at(self, x, y):
        """Return (kind, ids) at widget position (x, y).

        kind is 'element' or 'node' (or None).
        """
        if not self._grid or self._grid.ne == 0:
            return None, []

        mvp = self._model_view_proj()
        fbo = self._ensure_fbo()
        fbo.bind()
        gl = self._gl
        gl.glViewport(0, 0, max(1, self.width()), max(1, self.height()))
        gl.glClearColor(0, 0, 0, 1)
        gl.glClear(gl.GL_COLOR_BUFFER_BIT)

        # unique colour per element triangle --------------------------
        ne = self._grid.ne
        faces = np.asarray(self._grid.in_, dtype=np.int64)
        flat = faces.reshape(-1)
        px = np.asarray(self._grid.x, np.float64)[flat - 1]
        py = np.asarray(self._grid.y, np.float64)[flat - 1]
        ids = np.repeat(np.arange(1, ne + 1, dtype=np.int64), 3)

        data = np.empty((len(flat), 6), dtype=np.float32)
        data[:, 0] = px
        data[:, 1] = py
        for i in range(len(flat)):
            r, g, b = _id_to_color(int(ids[i]))
            data[i, 2] = r
            data[i, 3] = g
            data[i, 4] = b
            data[i, 5] = 1.0

        self._prog.bind()
        self._id_vao.bind()
        self._id_vbo.bind()
        self._id_vbo.allocate(data.tobytes(), data.nbytes)
        stride = 6 * 4
        # VBO is still bound: VAO records these bindings.
        self._prog.enableAttributeArray(0)
        self._prog.setAttributeBuffer(0, _GL_FLOAT, 0, 2, stride)
        self._prog.enableAttributeArray(1)
        self._prog.setAttributeBuffer(1, _GL_FLOAT, 2 * 4, 4, stride)
        self._id_vbo.release()
        self._prog.setUniformValue("mvp", mvp)
        gl.glDrawArrays(_GL_TRIANGLES, 0, len(flat))
        self._id_vao.release()
        self._prog.release()

        wx, wy = int(round(x)), int(round(y))
        wx = max(0, min(wx, self.width() - 1))
        wy = max(0, min(wy, self.height() - 1))
        rid = 0
        try:
            img = fbo.toImage()          # GL_RGBA readback via Qt
            if 0 <= wx < img.width() and 0 <= wy < img.height():
                c = img.pixelColor(wx, img.height() - 1 - wy)
                rid = (c.red() << 16) | (c.green() << 8) | c.blue()
        except Exception:
            # fall back to raw glReadPixels (works on some platforms)
            buf = np.zeros(4, dtype=np.uint8)
            try:
                self._gl_read_pixels(wx, wy, buf)
                rid = (int(buf[0]) << 16) | (int(buf[1]) << 8) | int(buf[2])
            except Exception:
                rid = 0
        fbo.release()
        gl.glViewport(0, 0, max(1, self.width()), max(1, self.height()))
        self.update()

        if rid != 0:
            return "element", [int(rid) - 1]

        # node picking: nearest node within screen tolerance ----------
        return self._pick_node(x, y)

    @staticmethod
    def _gl_read_pixels(wx, wy, buf):
        """Read a single RGBA pixel, preferring PyOpenGL (Qt's GL
        wrappers expose different signatures across PyQt5 builds)."""
        try:
            from OpenGL.GL import glReadPixels, GL_RGBA, GL_UNSIGNED_BYTE
            glReadPixels(wx, wy, 1, 1, GL_RGBA, GL_UNSIGNED_BYTE, buf)
        except Exception:
            gl = QOpenGLContext.currentContext().versionFunctions()
            gl.glReadPixels(wx, wy, 1, 1, _GL_RGBA, _GL_UNSIGNED_BYTE,
                            buf)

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

    # ------------------------------------------------------------------
    def paintRubberBand(self, rect):
        # overlay is painted in paintGL via a pass over the widget; for a
        # simpler approach we just schedule a redraw.
        self.update()
