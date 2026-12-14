"""Dock/panel widgets for the pygridbldr GUI."""

from __future__ import annotations

from PyQt5.QtCore import Qt, pyqtSignal
from PyQt5.QtWidgets import (
    QWidget, QVBoxLayout, QHBoxLayout, QFormLayout, QGroupBox,
    QListWidget, QListWidgetItem, QDoubleSpinBox, QSpinBox,
    QCheckBox, QLabel, QPushButton,
)

from ..core.grid import Grid, AreaProperties


class AreaPropertiesPanel(QWidget):
    """Editable properties of the mesh areas (boundaries plus target
    element size / stretching / holes)."""

    propsChanged = pyqtSignal()

    def __init__(self, parent=None):
        super().__init__(parent)
        self._grid = None
        self._current = 0            # 0-based area index
        self._updating = False

        lay = QVBoxLayout(self)
        lay.setContentsMargins(6, 6, 6, 6)

        self.area_list = QListWidget()
        self.area_list.currentRowChanged.connect(self._on_row)
        lay.addWidget(QLabel("Areas"))
        lay.addWidget(self.area_list, 1)

        # properties ------------------------------------------------
        gb = QGroupBox("Properties")
        form = QFormLayout(gb)

        self.edit_elength = QDoubleSpinBox()
        self.edit_elength.setRange(1e-6, 1e12)
        self.edit_elength.setDecimals(6)
        self.edit_elength.valueChanged.connect(self._on_prop)

        self.edit_yelength = QDoubleSpinBox()
        self.edit_yelength.setRange(1e-6, 1e12)
        self.edit_yelength.setDecimals(6)
        self.edit_yelength.valueChanged.connect(self._on_prop)

        self.edit_stretch = QDoubleSpinBox()
        self.edit_stretch.setRange(0.1, 100.0)
        self.edit_stretch.setDecimals(3)
        self.edit_stretch.valueChanged.connect(self._on_prop)

        self.edit_ndrop = QSpinBox()
        self.edit_ndrop.setRange(0, 100)
        self.edit_ndrop.valueChanged.connect(self._on_prop)

        self.chk_hole = QCheckBox("hole")
        self.chk_hole.toggled.connect(self._on_prop)

        form.addRow("elength", self.edit_elength)
        form.addRow("y elength", self.edit_yelength)
        form.addRow("stretch", self.edit_stretch)
        form.addRow("ndrop rate", self.edit_ndrop)
        form.addRow("", self.chk_hole)
        lay.addWidget(gb)

        # actions ---------------------------------------------------
        act = QHBoxLayout()
        self.btn_add = QPushButton("+ area")
        self.btn_del = QPushButton("- area")
        self.btn_add.clicked.connect(self._add_area)
        self.btn_del.clicked.connect(self._del_area)
        act.addWidget(self.btn_add)
        act.addWidget(self.btn_del)
        lay.addLayout(act)

        lay.addStretch(1)

    # ------------------------------------------------------------------
    def set_grid(self, grid: Grid):
        self._grid = grid
        self._refresh()

    def current_area(self) -> int:
        """1-based number of the selected area, 0 if none."""
        row = self.area_list.currentRow()
        if row < 0:
            return 0
        return row + 1

    def _refresh(self):
        self._updating = True
        self.area_list.clear()
        if self._grid is not None:
            for a in range(1, self._grid.area + 1):
                if a <= len(self._grid.bn) and self._grid.bn[a - 1]:
                    n = len(self._grid.bn[a - 1]) - 1
                else:
                    n = 0
                item = QListWidgetItem(f"Area {a}  ({n} bnd nodes)")
                if a <= len(self._grid.hole) and self._grid.hole[a - 1]:
                    item.setText(item.text() + "  [hole]")
                self.area_list.addItem(item)
        self._updating = False
        if self.area_list.count() > 0 and self.area_list.currentRow() < 0:
            self.area_list.setCurrentRow(0)
        else:
            self._load_props()

    def _on_row(self, row):
        self._load_props()

    def _load_props(self):
        self._updating = True
        if self._grid is None or self.area_list.currentRow() < 0:
            for w in (self.edit_elength, self.edit_yelength,
                      self.edit_stretch, self.edit_ndrop, self.chk_hole):
                w.setEnabled(False)
            self._updating = False
            return
        i = self.area_list.currentRow()          # 0-based
        self._current = i
        for w in (self.edit_elength, self.edit_yelength,
                  self.edit_stretch, self.edit_ndrop, self.chk_hole):
            w.setEnabled(True)
        if i < len(self._grid.elength):
            self.edit_elength.setValue(self._grid.elength[i])
            self.edit_yelength.setValue(self._grid.y_elength[i])
            self.edit_stretch.setValue(self._grid.stretch_factor[i])
            self.edit_ndrop.setValue(self._grid.ndrop_rate[i])
            self.chk_hole.setChecked(
                i < len(self._grid.hole) and self._grid.hole[i])
        self._updating = False

    def _on_prop(self, *_):
        if self._updating or self._grid is None:
            return
        i = self._current
        if i < 0 or i >= self._grid.area:
            return
        while len(self._grid.elength) <= i:
            self._grid.elength.append(200.0)
            self._grid.y_elength.append(200.0)
            self._grid.stretch_factor.append(2.0)
            self._grid.ndrop_rate.append(1)
            self._grid.hole.append(False)
        self._grid.elength[i] = self.edit_elength.value()
        self._grid.y_elength[i] = self.edit_yelength.value()
        self._grid.stretch_factor[i] = self.edit_stretch.value()
        self._grid.ndrop_rate[i] = self.edit_ndrop.value()
        self._grid.hole[i] = self.chk_hole.isChecked()
        # update the list label (hole indicator)
        self._refresh()
        self.area_list.setCurrentRow(i)
        self.propsChanged.emit()

    def _add_area(self):
        if self._grid is None:
            return
        a = self._grid.area + 1
        # duplicate the selected area's boundary as a starting point
        src = self.area_list.currentRow()
        if src >= 0 and len(self._grid.bn) > src:
            self._grid.set_area_boundary(a, self._grid.bn[src])
        else:
            self._grid.set_area_boundary(a, [1, 1, 1, 1])
        self._grid.plot_area.append(True)
        self._refresh()
        self.area_list.setCurrentRow(a - 1)
        self.propsChanged.emit()

    def _del_area(self):
        if self._grid is None or self._grid.area <= 1:
            return
        i = self.area_list.currentRow()
        if i < 0:
            return
        self._grid.bn.pop(i)
        self._grid.hole.pop(i)
        self._grid.elength.pop(i)
        self._grid.y_elength.pop(i)
        self._grid.stretch_factor.pop(i)
        self._grid.ndrop_rate.pop(i)
        self._grid.plot_area.pop(i)
        self._refresh()
        self.propsChanged.emit()


class SelectionPanel(QWidget):
    """Shows the currently selected elements/nodes."""

    def __init__(self, parent=None):
        super().__init__(parent)
        lay = QVBoxLayout(self)
        lay.setContentsMargins(6, 6, 6, 6)

        self.lbl_elems = QLabel("elements: none")
        self.lbl_nodes = QLabel("nodes: none")
        lay.addWidget(self.lbl_elems)
        lay.addWidget(self.lbl_nodes)
        lay.addStretch(1)

    def update_elems(self, indices):
        n = len(indices)
        self.lbl_elems.setText(
            f"elements: {n}   " + self._preview(indices))

    def update_nodes(self, indices):
        n = len(indices)
        self.lbl_nodes.setText(
            f"nodes: {n}   " + self._preview(indices))

    @staticmethod
    def _preview(indices):
        if not indices:
            return ""
        parts = [str(i + 1) for i in indices[:12]]
        s = ", ".join(parts)
        if len(indices) > 12:
            s += ", ..."
        return s
