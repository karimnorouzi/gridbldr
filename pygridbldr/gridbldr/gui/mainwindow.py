"""Main window for the pygridbldr GUI."""

from __future__ import annotations

import os
import math

from PyQt5.QtCore import Qt, QThread, pyqtSignal, QObject
from PyQt5.QtWidgets import (
    QMainWindow, QAction, QWidgetAction, QFileDialog, QMessageBox,
    QDockWidget, QLabel, QToolBar, QProgressBar, QCheckBox, QComboBox,
    QWidget, QHBoxLayout, QPlainTextEdit, QInputDialog, QMenu,
)

from ..core.grid import Grid
from ..core import iofmt
from ..core import generator
from ..core import ascii_io, bc, wells, overlay as ovr_mod
from ..core import editing, checks, fielddata, raster, krige
from ..core import vector, basin, river, quality, meshio_io
from ..core import simplegen, connections
from ..core import hydrograph as hyd_mod
from ..core import cuts as cuts_mod

from .meshwidget import create_mesh_view
from .panels import AreaPropertiesPanel, SelectionPanel

DEMO_DIR = os.path.join(os.path.dirname(__file__), "..", "..", "..", "demo")


class _GenerateWorker(QObject):
    """Runs mesh generation in a background thread."""

    progress = pyqtSignal(int, str)
    finished_ok = pyqtSignal(object)
    failed = pyqtSignal(str)

    def __init__(self, grid: Grid, engine: str):
        super().__init__()
        self._grid = grid
        self._engine = engine

    def run(self):
        try:
            out = generator.generate(
                self._grid,
                progress=self._progress_cb,
                engine=self._engine_for_thread())
            self.finished_ok.emit(out)
        except Exception as exc:            # noqa: BLE001
            self.failed.emit(str(exc))

    def _progress_cb(self, pct, msg):
        # called from the generator inside the worker thread; emit
        # through the (queued) signal so the main thread receives it.
        self.progress.emit(pct, msg)

    def _engine_for_thread(self):
        """Engine selection that is safe to run off the main thread.

        The gmsh python-module needs the main interpreter thread
        (it installs a SIGINT handler), so it cannot run inside the
        worker thread.  Fall back to the ``triangle`` executable
        (subprocess) or the native advancing-front scheme instead.
        """
        import shutil

        if self._engine != "auto":
            if self._engine == "gmsh":
                # not used: gmsh is handled synchronously on the main
                # thread; a worker never receives it.  Defensive:
                if not shutil.which("triangle"):
                    return "advancing_front"
                return "triangle"
            return self._engine
        if not shutil.which("triangle"):
            return "advancing_front"
        return "triangle"


class MainWindow(QMainWindow):
    """Top-level window."""

    def __init__(self, grid=None):
        super().__init__()
        self.setWindowTitle("pygridbldr - mesh GUI")
        self.resize(1280, 820)

        self.grid = grid or Grid()
        self._worker = None
        self._thread = None
        self._file_path = None
        # workspace extras (field data / raster / overlay)
        self._field_data: fielddata.FieldData | None = None
        self._raster: raster.Raster | None = None
        self._overlay: ovr_mod.Overlay | None = None
        # workspace extras (vector / basin / river)
        self._mprops: vector.MProps | None = None
        self._velocity: list | None = None
        self._basin_num: list | None = None
        self._basin_exits: dict | None = None
        self._hydrographs: list | None = None

        # central mesh view ------------------------------------------
        # OpenGL when available, otherwise the software (QPainter)
        # fallback; both implement the same widget API.
        self._backend, self.view = create_mesh_view()
        self.setCentralWidget(self.view)

        # docks -------------------------------------------------------
        self.area_panel = AreaPropertiesPanel()
        self.sel_panel = SelectionPanel()
        self.log = QPlainTextEdit()
        self.log.setReadOnly(True)

        self._add_dock("Areas", self.area_panel, Qt.LeftDockWidgetArea)
        self._add_dock("Selection", self.sel_panel, Qt.RightDockWidgetArea)
        self._add_dock("Log", self.log, Qt.BottomDockWidgetArea)

        # connect signal/slots -----------------------------------------
        self.view.elementSelected.connect(self.sel_panel.update_elems)
        self.view.nodeSelected.connect(self.sel_panel.update_nodes)
        self.view.mouseMoved.connect(self._on_mouse_moved)
        self.view.viewChanged.connect(self._on_view_changed)
        self.area_panel.propsChanged.connect(self._on_props_changed)

        self._build_actions()
        self._build_view_menu()
        self._build_toolbar()
        self._build_statusbar()

        self._set_grid(grid)

    # ==================================================================
    def _add_dock(self, title, widget, area):
        dock = QDockWidget(title, self)
        dock.setWidget(widget)
        dock.setObjectName(title)
        self.addDockWidget(area, dock)
        return dock

    # ==================================================================
    def _build_actions(self):
        self.act_open = QAction("&Open...", self)
        self.act_open.setShortcut("Ctrl+O")
        self.act_open.triggered.connect(self.open_file)

        self.act_generate = QAction("&Generate mesh", self)
        self.act_generate.setShortcut("Ctrl+G")
        self.act_generate.triggered.connect(self.generate_mesh)

        self.act_save = QAction("&Save...", self)
        self.act_save.setShortcut("Ctrl+S")
        self.act_save.triggered.connect(self.save_mesh)

        self.act_save_2dm = QAction("Export &.2dm...", self)
        self.act_save_2dm.triggered.connect(self.save_2dm)

        self.act_quit = QAction("&Quit", self)
        self.act_quit.setShortcut("Ctrl+Q")
        self.act_quit.triggered.connect(self.close)

        self.act_fit = QAction("&Fit view", self)
        self.act_fit.setShortcut("F")
        self.act_fit.triggered.connect(self.view.fit_view)

        self.act_clear_sel = QAction("&Clear selection", self)
        self.act_clear_sel.triggered.connect(self.view.clear_selection)

        self.act_delete_elems = QAction("&Delete selected elements", self)
        self.act_delete_elems.setShortcut("Del")
        self.act_delete_elems.triggered.connect(self.view.delete_selected_elements)

        menu = self.menuBar().addMenu("&File")

        imp = menu.addMenu("&Import")
        a = QAction("Lists (.&imp)...", self); a.triggered.connect(self.import_imp); imp.addAction(a)
        a = QAction("GMS &.2dm...", self); a.triggered.connect(self.import_2dm); imp.addAction(a)
        a = QAction("Grid &.grd ascii...", self); a.triggered.connect(self.import_ascii); imp.addAction(a)
        a = QAction("Grid &.grd binary...", self); a.triggered.connect(self.import_binary); imp.addAction(a)
        a = QAction("&Overlay (.ovr)...", self); a.triggered.connect(self.import_overlay); imp.addAction(a)
        imp.addSeparator()
        a = QAction("Shapefile &boundary...", self); a.triggered.connect(self.import_shp_boundary); imp.addAction(a)
        a = QAction("Shapefile &stream/river...", self); a.triggered.connect(self.import_shp_stream); imp.addAction(a)
        a = QAction("Shapefile boundary + &stream...", self); a.triggered.connect(self.import_shp_both); imp.addAction(a)

        menu.addAction(self.act_open)
        menu.addAction(self.act_generate)
        menu.addSeparator()
        menu.addMenu(imp)
        menu.addSeparator()

        exp = menu.addMenu("&Export")
        a = QAction("All to ascii...", self); a.triggered.connect(self.export_all_ascii); exp.addAction(a)
        a = QAction("&Tecplot...", self); a.triggered.connect(self.export_tecplot); exp.addAction(a)
        a = QAction("HydroGeoSphere (&grok)...", self); a.triggered.connect(self.export_grok); exp.addAction(a)
        exp.addSeparator()
        a = QAction("&Overlay...", self); a.triggered.connect(self.export_overlay); exp.addAction(a)
        a = QAction("Overlay with tags...", self); a.triggered.connect(self.export_overlay_tagged); exp.addAction(a)
        exp.addSeparator()
        a = QAction("Outer boundary .dig...", self); a.triggered.connect(self.export_ob_dig); exp.addAction(a)
        a = QAction("Outer boundary ordered node list...", self); a.triggered.connect(self.export_ob_olist); exp.addAction(a)
        a = QAction("All area boundaries as .dig...", self); a.triggered.connect(self.export_area_digs); exp.addAction(a)
        exp.addSeparator()
        a = QAction("OpenDX (.dx) from chosen nodes...", self); a.triggered.connect(self.export_opendx); exp.addAction(a)
        exp.addSeparator()
        a = QAction("V&TK / mesh...", self); a.triggered.connect(self.export_vtk_file); exp.addAction(a)

        menu.addSeparator()
        menu.addAction(self.act_save)
        menu.addAction(self.act_save_2dm)
        menu.addSeparator()

        mdata = menu.addMenu("&Data files")
        a = QAction("Field data...", self); a.triggered.connect(self.import_field_data); mdata.addAction(a)
        a = QAction("Raster (.asc)...", self); a.triggered.connect(self.import_raster); mdata.addAction(a)
        a = QAction("Raster (.e00)...", self); a.triggered.connect(self.import_raster_e00); mdata.addAction(a)
        a = QAction("Node elevations from CSV...", self); a.triggered.connect(self.import_node_elevations_csv); mdata.addAction(a)
        mdata.addSeparator()
        a = QAction("Save nprop ascii...", self); a.triggered.connect(self.save_nprop_ascii); mdata.addAction(a)
        a = QAction("Save nprop binary...", self); a.triggered.connect(self.save_nprop_binary); mdata.addAction(a)
        a = QAction("Save nprop to GMS scalar (.scl)...", self); a.triggered.connect(self.save_nprop_gms_scalar); mdata.addAction(a)
        a = QAction("Save eprop ascii...", self); a.triggered.connect(self.save_eprop_ascii); mdata.addAction(a)
        a = QAction("Save eprop binary...", self); a.triggered.connect(self.save_eprop_binary); mdata.addAction(a)
        a = QAction("Save chosen nodes...", self); a.triggered.connect(self.save_nch_ascii); mdata.addAction(a)

        mdata.addSeparator()
        a = QAction("Read nprop...", self); a.triggered.connect(self.load_nprop); mdata.addAction(a)
        a = QAction("Read nprop from GMS scalar (.scl)...", self); a.triggered.connect(self.load_nprop_gms_scalar); mdata.addAction(a)
        a = QAction("Read eprop...", self); a.triggered.connect(self.load_eprop); mdata.addAction(a)
        a = QAction("Read chosen nodes...", self); a.triggered.connect(self.load_nch); mdata.addAction(a)
        mdata.addSeparator()
        a = QAction("Read raw ascii NPROP (raw_ascii_nprop.dat)", self); a.triggered.connect(self.load_raw_nprop); mdata.addAction(a)
        a = QAction("Read raw ascii EPROP (raw_ascii_eprop.dat)", self); a.triggered.connect(self.load_raw_eprop); mdata.addAction(a)

        menu.addSeparator()
        menu.addAction(self.act_quit)
        menu.addSeparator()

        # ---- Generate menu (winlaf.f90 generate_menu) ----
        mg = self.menuBar().addMenu("&Generate")
        a = QAction("&Irregular (boundary -> generate)", self)
        a.triggered.connect(self.generate_mesh); mg.addAction(a)
        mg.addSeparator()
        a = QAction("&Rectangular uniform...", self)
        a.triggered.connect(self.gen_rectangular); mg.addAction(a)
        a = QAction("Rectangular &variable (.GLINES)...", self)
        a.triggered.connect(self.gen_rect_variable); mg.addAction(a)
        mg.addSeparator()
        a = QAction("&Wedge...", self)
        a.triggered.connect(self.gen_wedge); mg.addAction(a)
        a = QAction("&Layered cross-section...", self)
        a.triggered.connect(self.gen_layered); mg.addAction(a)

        menu = self.menuBar().addMenu("&Edit")

        msel = menu.addMenu("&Select")
        a = QAction("Clear selection", self); a.triggered.connect(self.view.clear_selection); msel.addAction(a)
        msel.addSeparator()
        a = QAction("Set 1st-type bc...", self); a.triggered.connect(self.set_bc_1); msel.addAction(a)
        a = QAction("Set 2nd-type bc...", self); a.triggered.connect(self.set_bc_2); msel.addAction(a)
        a = QAction("Set 3rd-type bc...", self); a.triggered.connect(self.set_bc_3); msel.addAction(a)
        a = QAction("Clear chosen bc", self); a.triggered.connect(self.clear_bc); msel.addAction(a)
        msel.addSeparator()
        a = QAction("Head = elevation", self); a.triggered.connect(self.head_eq_elev); msel.addAction(a)
        a = QAction("Head = nprop", self); a.triggered.connect(self.head_eq_nprop); msel.addAction(a)
        msel.addSeparator()
        a = QAction("Expand chosen nodes", self); a.triggered.connect(self.expand_n_chosen); msel.addAction(a)

        mmesh = menu.addMenu("&Mesh")
        a = QAction("Trim selected elements", self); a.triggered.connect(self.trim_elems); mmesh.addAction(a)
        a = QAction("Refine selected elements", self); a.triggered.connect(self.refine_elems); mmesh.addAction(a)
        a = QAction("Split mesh along chosen segments", self); a.triggered.connect(self.split_mesh_selected); mmesh.addAction(a)
        a = QAction("Chosen segment length", self); a.triggered.connect(self.cseg_length); mmesh.addAction(a)
        a = QAction("Toggle segment path (2 chosen nodes)", self); a.triggered.connect(self.seg_path); mmesh.addAction(a)
        a = QAction("Refine chosen boundary segments...", self); a.triggered.connect(self.refine_boundary); mmesh.addAction(a)
        a = QAction("Apply cuts from .GEN...", self); a.triggered.connect(self.apply_cuts_gen); mmesh.addAction(a)
        a = QAction("Relax grid", self); a.triggered.connect(self.relax_grid); mmesh.addAction(a)
        mmesh.addSeparator()
        a = QAction("Toggle hole at cursor...", self); a.triggered.connect(self.make_hole); mmesh.addAction(a)
        a = QAction("Area numbers from .GEN...", self); a.triggered.connect(self.area_num_from_gen); mmesh.addAction(a)
        a = QAction("Fit in .OVR...", self); a.triggered.connect(self.fit_in_ovr); mmesh.addAction(a)

        mseg = menu.addMenu("&Segments")
        a = QAction("Info (chosen segment)", self); a.triggered.connect(self.segment_info); mseg.addAction(a)
        a = QAction("Make boundary segments (bs)", self); a.triggered.connect(self.make_bnd_segs); mseg.addAction(a)
        a = QAction("Fix short segments (batch)...", self); a.triggered.connect(self.fix_short_segs); mseg.addAction(a)
        a = QAction("Make chosen nodes from segments", self); a.triggered.connect(self.seg2_cnodes); mseg.addAction(a)
        mseg.addSeparator()
        a = QAction("Split mesh along chosen segments", self); a.triggered.connect(self.split_mesh_selected); mseg.addAction(a)
        a = QAction("Chosen segment length", self); a.triggered.connect(self.cseg_length); mseg.addAction(a)
        a = QAction("Toggle segment path (2 chosen nodes)", self); a.triggered.connect(self.seg_path); mseg.addAction(a)

        mnode = menu.addMenu("&Node")
        a = QAction("Move node...", self); a.triggered.connect(self.move_node); mnode.addAction(a)
        a = QAction("&Optimize (bandwidth)", self); a.triggered.connect(self.optimize_bandwidth); mnode.addAction(a)
        a = QAction("Relax chosen nodes", self); a.triggered.connect(self.relax_chosen); mnode.addAction(a)
        mnode.addSeparator()
        a = QAction("Delete 4-connections", self); a.triggered.connect(self.delete_valency4); mnode.addAction(a)
        a = QAction("Relax nprop surface", self); a.triggered.connect(self.relax_nprop); mnode.addAction(a)
        a = QAction("Translate to origin", self); a.triggered.connect(self.normalize_origin); mnode.addAction(a)
        mnode.addSeparator()
        a = QAction("Assign nprop...", self); a.triggered.connect(self.assign_nprop); mnode.addAction(a)
        a = QAction("Transform nprop...", self); a.triggered.connect(self.transform_nprop); mnode.addAction(a)
        a = QAction("Inverse-distance transform nprop...", self); a.triggered.connect(self.transform_nprop_idw); mnode.addAction(a)
        mnode.addSeparator()
        a = QAction("nprop from eprop", self); a.triggered.connect(self.nprop_from_eprop); mnode.addAction(a)
        a = QAction("eprop from nprop", self); a.triggered.connect(self.eprop_from_nprop); mnode.addAction(a)
        mnode.addSeparator()
        nx = mnode.addMenu("X&tras")
        a = QAction("Import raw ascii NPROP...", self); a.triggered.connect(self.import_raw_nprop); nx.addAction(a)
        a = QAction("Overlay to TECPLOT from nprop...", self); a.triggered.connect(self.ovr2tec_nprop); nx.addAction(a)
        a = QAction("Boundaries to TECPLOT from nprop...", self); a.triggered.connect(self.bnd2tec_nprop); nx.addAction(a)
        a = QAction("Nprop vs npoints at a node...", self); a.triggered.connect(self.krig_npoints); nx.addAction(a)
        a = QAction("Save node info...", self); a.triggered.connect(self.save_node_info); nx.addAction(a)
        a = QAction("Save node connection info to CONNECT.LST...", self); a.triggered.connect(self.save_connect_lst); nx.addAction(a)
        a = QAction("Pressure head from NPROP - Y coordinate", self); a.triggered.connect(self.pressure_head); nx.addAction(a)
        a = QAction("Set origin at xmin,ymin", self); a.triggered.connect(self.normalize_origin); nx.addAction(a)

        melem = menu.addMenu("&Element")
        a = QAction("Info (selected element)", self); a.triggered.connect(self.element_info); melem.addAction(a)
        a = QAction("Trim selected elements", self); a.triggered.connect(self.trim_elems); melem.addAction(a)
        a = QAction("Refine selected elements", self); a.triggered.connect(self.refine_elems); melem.addAction(a)
        msel2 = melem.addMenu("Sel&ection")
        a = QAction("Expand chosen elements", self); a.triggered.connect(self.expand_e_chosen); msel2.addAction(a)
        melem.addSeparator()
        a = QAction("eprop from area", self); a.triggered.connect(self.eprop_from_area); melem.addAction(a)
        a = QAction("area from eprop", self); a.triggered.connect(self.area_from_eprop); melem.addAction(a)
        a = QAction("Assign eprop...", self); a.triggered.connect(self.assign_eprop); melem.addAction(a)
        a = QAction("Transform eprop...", self); a.triggered.connect(self.transform_eprop); melem.addAction(a)
        a = QAction("Max angle -> eprop", self); a.triggered.connect(self.max_angle_to_eprop); melem.addAction(a)
        melem.addSeparator()
        mx = melem.addMenu("&Xtras")
        a = QAction("NPROP -> EPROP", self); a.triggered.connect(self.eprop_from_nprop); mx.addAction(a)
        a = QAction("Calculate gradient from nprop", self); a.triggered.connect(self.nprop_gradient_to_eprop); mx.addAction(a)
        a = QAction("Write chosen elements as quads...", self); a.triggered.connect(self.write_chosen_as_quads); mx.addAction(a)
        a = QAction("Element area number -> EPROP", self); a.triggered.connect(self.eprop_from_area); mx.addAction(a)
        a = QAction("EPROP -> Element area number", self); a.triggered.connect(self.area_from_eprop); mx.addAction(a)
        a = QAction("Import raw ascii EPROP...", self); a.triggered.connect(self.import_raw_eprop); mx.addAction(a)
        a = QAction("Max angle -> EPROP", self); a.triggered.connect(self.max_angle_to_eprop); mx.addAction(a)

        mfield = menu.addMenu("&Field data")
        a = QAction("Krige to chosen nodes", self); a.triggered.connect(self.krige_nodes); mfield.addAction(a)
        a = QAction("Krige to chosen elements", self); a.triggered.connect(self.krige_elements); mfield.addAction(a)
        a = QAction("Fit semivariogram", self); a.triggered.connect(self.fit_variogram); mfield.addAction(a)

        mrast = menu.addMenu("&Raster")
        a = QAction("Raster to nprop", self); a.triggered.connect(self.raster_to_nprop); mrast.addAction(a)
        a = QAction("Raster to eprop", self); a.triggered.connect(self.raster_to_eprop); mrast.addAction(a)
        a = QAction("Raster to field data (fld)", self); a.triggered.connect(self.raster_to_fld); mrast.addAction(a)
        a = QAction("Krige raster from field data...", self); a.triggered.connect(self.krige_raster); mrast.addAction(a)
        a = QAction("Relax raster", self); a.triggered.connect(self.relax_raster); mrast.addAction(a)
        a = QAction("Trim raster to grid", self); a.triggered.connect(self.trim_raster); mrast.addAction(a)
        mrast.addSeparator()
        a = QAction("Overlay to TECPLOT from raster...", self); a.triggered.connect(self.ovr2tec_raster); mrast.addAction(a)
        a = QAction("Field data to TECPLOT from raster...", self); a.triggered.connect(self.fld2tec_raster); mrast.addAction(a)
        mrast.addSeparator()
        a = QAction("Save raster...", self); a.triggered.connect(self.save_raster); mrast.addAction(a)
        a = QAction("Kill raster", self); a.triggered.connect(self.kill_raster); mrast.addAction(a)
        a = QAction("Show raster", self); a.triggered.connect(self.show_raster); mrast.addAction(a)

        mwell = menu.addMenu("&Wells")
        a = QAction("Show potential well locations...", self); a.triggered.connect(self.show_wells); mwell.addAction(a)
        a = QAction("Read well file...", self); a.triggered.connect(self.read_wells); mwell.addAction(a)
        a = QAction("Make wells", self); a.triggered.connect(self.make_wells); mwell.addAction(a)
        a = QAction("Refine wells", self); a.triggered.connect(self.refine_wells); mwell.addAction(a)

        mbc = menu.addMenu("&Boundary conditions")
        a = QAction("Save bc...", self); a.triggered.connect(self.save_bc); mbc.addAction(a)
        a = QAction("Load bc...", self); a.triggered.connect(self.load_bc); mbc.addAction(a)
        a = QAction("Save bc ascii...", self); a.triggered.connect(self.save_bc_ascii); mbc.addAction(a)
        a = QAction("Load bc ascii...", self); a.triggered.connect(self.load_bc_ascii); mbc.addAction(a)
        mbc.addSeparator()
        a = QAction("Export bc...", self); a.triggered.connect(self.export_bc); mbc.addAction(a)
        a = QAction("Load exported bc...", self); a.triggered.connect(self.load_export_bc); mbc.addAction(a)
        mbc.addSeparator()
        a = QAction("Reset boundary node types", self); a.triggered.connect(self.set_bnode_types); mbc.addAction(a)
        mbc.addSeparator()
        a = QAction("Stream function file...", self); a.triggered.connect(self.sfunc); mbc.addAction(a)
        a = QAction("ltg3 file...", self); a.triggered.connect(self.ltg3); mbc.addAction(a)
        a = QAction("Flux leaving file...", self); a.triggered.connect(self.flux_leaving); mbc.addAction(a)

        mvec = menu.addMenu("&Velocity")
        a = QAction("Read material properties...", self); a.triggered.connect(self.read_mprops); mvec.addAction(a)
        a = QAction("Calculate element velocities", self); a.triggered.connect(self.calc_velocity); mvec.addAction(a)
        mvec.addSeparator()
        a = QAction("Read evec ascii...", self); a.triggered.connect(self.read_evec_ascii); mvec.addAction(a)
        a = QAction("Read evec binary...", self); a.triggered.connect(self.read_evec_binary); mvec.addAction(a)
        a = QAction("Save velocity to evec ascii...", self); a.triggered.connect(self.save_evec_ascii); mvec.addAction(a)
        a = QAction("Save velocity to .fld...", self); a.triggered.connect(self.save_velocity_fld); mvec.addAction(a)
        a = QAction("Export velocity VTK...", self); a.triggered.connect(self.export_vtk); mvec.addAction(a)
        a = QAction("Export velocity quiver PNG...", self); a.triggered.connect(self.export_quiver_png); mvec.addAction(a)

        mbasin = menu.addMenu("&Basins")
        a = QAction("Delineate basins", self); a.triggered.connect(self.delineate_basins); mbasin.addAction(a)
        a = QAction("Basin summary...", self); a.triggered.connect(self.basin_summary); mbasin.addAction(a)
        a = QAction("Exit elevations -> log", self); a.triggered.connect(self.basin_exit_log); mbasin.addAction(a)
        a = QAction("nprop from exit elevation", self); a.triggered.connect(self.nprop_from_basin_exit); mbasin.addAction(a)
        a = QAction("Remove plateaus (nprop)", self); a.triggered.connect(self.remove_plateaus); mbasin.addAction(a)

        mriv = menu.addMenu("&River")
        a = QAction("Read reach file...", self); a.triggered.connect(self.read_reach); mriv.addAction(a)
        a = QAction("Save reach file...", self); a.triggered.connect(self.save_reach); mriv.addAction(a)
        a = QAction("Read HEC2 cross sections...", self); a.triggered.connect(self.read_hec2); mriv.addAction(a)
        a = QAction("Project HEC2 onto reach", self); a.triggered.connect(self.hec2_project); mriv.addAction(a)
        a = QAction("Assign HEC2 elevations (nprop)", self); a.triggered.connect(self.hec2_elev); mriv.addAction(a)
        a = QAction("Chain segments to reach", self); a.triggered.connect(self.chain_reach); mriv.addAction(a)
        a = QAction("Calc element gradient vectors (evx/evy)", self); a.triggered.connect(self.calc_grad_vec); mriv.addAction(a)

        mhyd = menu.addMenu("&Hydrograph")
        a = QAction("Add hydrograph from chosen nodes", self); a.triggered.connect(self.add_hydrograph); mhyd.addAction(a)
        a = QAction("Read hydrograph...", self); a.triggered.connect(self.read_hydrograph); mhyd.addAction(a)
        a = QAction("Save hydrograph...", self); a.triggered.connect(self.save_hydrograph); mhyd.addAction(a)

        mqual = menu.addMenu("&Quality")
        a = QAction("Mesh quality analysis...", self); a.triggered.connect(self.quality_analysis); mqual.addAction(a)
        a = QAction("Write quality report...", self); a.triggered.connect(self.write_quality_report); mqual.addAction(a)

        menu.addAction(self.act_clear_sel)
        menu.addAction(self.act_delete_elems)
        menu.addSeparator()
        menu.addMenu(msel)
        menu.addMenu(mmesh)
        menu.addMenu(mnode)
        menu.addMenu(melem)
        menu.addMenu(mfield)
        menu.addMenu(mrast)
        menu.addMenu(mwell)
        menu.addMenu(mbc)
        menu.addMenu(mvec)
        menu.addMenu(mbasin)
        menu.addMenu(mriv)
        menu.addMenu(mhyd)
        menu.addMenu(mqual)

        menu = self.menuBar().addMenu("&Check")
        a = QAction("Zero-area elements", self); a.triggered.connect(self.check_zero_area); menu.addAction(a)
        a = QAction("Closest node pairs", self); a.triggered.connect(self.check_closest); menu.addAction(a)
        a = QAction("4 node connections", self); a.triggered.connect(self.delete_valency4); menu.addAction(a)
        a = QAction("Relax grid", self); a.triggered.connect(self.relax_grid); menu.addAction(a)
        menu.addSeparator()
        a = QAction("Write .chk file...", self); a.triggered.connect(self.write_chk); menu.addAction(a)

        menu = self.menuBar().addMenu("&Tool")
        a = QAction("Grid statistics (Info)", self); a.triggered.connect(self.grid_info); menu.addAction(a)
        a = QAction("Distance estimator...", self); a.triggered.connect(self.distance_est); menu.addAction(a)

    def _build_view_menu(self):
        menu = self.menuBar().addMenu("&View")
        menu.addAction(self.act_fit)
        menu.addSeparator()

        self.chk_elems = QCheckBox("elements")
        self.chk_elems.setChecked(True)
        self.chk_elems.toggled.connect(
            lambda v: setattr(self.view, "show_elements", v)
            or self.view.update())
        self.chk_edges = QCheckBox("edges")
        self.chk_edges.setChecked(True)
        self.chk_edges.toggled.connect(
            lambda v: setattr(self.view, "show_edges", v)
            or self.view.update())
        self.chk_nodes = QCheckBox("nodes")
        self.chk_nodes.setChecked(True)
        self.chk_nodes.toggled.connect(
            lambda v: setattr(self.view, "show_nodes", v)
            or self.view.update())
        self.chk_area = QCheckBox("area boundaries")
        self.chk_area.setChecked(True)
        self.chk_area.toggled.connect(
            lambda v: setattr(self.view, "show_area_boundaries", v)
            or self.view.update())
        self.chk_obn = QCheckBox("outer boundary")
        self.chk_obn.setChecked(True)
        self.chk_obn.toggled.connect(
            lambda v: setattr(self.view, "show_obn", v)
            or self.view.update())
        self.chk_color_area = QCheckBox("colour by area")
        self.chk_color_area.setChecked(True)
        self.chk_color_area.toggled.connect(self._on_color_mode)

        w = QWidget()
        lay = QHBoxLayout(w)
        lay.setContentsMargins(6, 6, 6, 6)
        for cb in (self.chk_elems, self.chk_edges, self.chk_nodes,
                   self.chk_area, self.chk_obn, self.chk_color_area):
            lay.addWidget(cb)
        action = QWidgetAction(self)
        action.setDefaultWidget(w)
        menu.addAction(action)

    def _build_toolbar(self):
        tb = QToolBar("Main")
        tb.setMovable(False)
        self.addToolBar(tb)

        tb.addAction(self.act_open)
        tb.addAction(self.act_generate)
        tb.addAction(self.act_save)
        tb.addSeparator()
        tb.addAction(self.act_fit)

        tb.addSeparator()
        self.engine_combo = QComboBox()
        self.engine_combo.addItems(["auto", "gmsh", "triangle",
                                    "advancing_front"])
        self.engine_combo.setToolTip("Mesh-generation engine")
        tb.addWidget(self.engine_combo)

        tb.addSeparator()
        for cb in (self.chk_elems, self.chk_edges, self.chk_nodes,
                   self.chk_area, self.chk_obn, self.chk_color_area):
            tb.addWidget(cb)

    def _build_statusbar(self):
        self.status = self.statusBar()
        self.pos_label = QLabel("  x: -   y: -  ")
        self.status.addPermanentWidget(self.pos_label)
        self.stats_label = QLabel("  ")
        self.status.addPermanentWidget(self.stats_label)
        self.progress = QProgressBar()
        self.progress.setMaximumWidth(220)
        self.progress.setVisible(False)
        self.status.addWidget(self.progress)

    # ==================================================================
    def _set_grid(self, grid):
        self.grid = grid
        self.view.set_grid(grid)
        self.area_panel.set_grid(grid)
        self.sel_panel.update_elems([])
        self.sel_panel.update_nodes([])
        self._update_stats()

    def _update_stats(self):
        if self.grid and self.grid.nn:
            s = self.grid.stats()
            self.stats_label.setText(
                f"  nodes: {s['nn']}  elements: {s['ne']}  "
                f"areas: {s['area']}  "
                f"bounds: ({s['xmin']:.2f}, {s['ymin']:.2f}) - "
                f"({s['xmax']:.2f}, {s['ymax']:.2f})  ")
        else:
            self.stats_label.setText("  empty grid  ")

    def _on_mouse_moved(self, x, y):
        self.pos_label.setText(f"  x: {x:.4g}   y: {y:.4g}  ")

    def _on_view_changed(self):
        pass

    def _on_props_changed(self):
        self._update_stats()
        self.view.mark_dirty()
        self.view.update()

    def _on_color_mode(self, checked):
        self.view.color_by_area = checked
        self.view._rebuild()
        self.view.update()

    # ==================================================================
    # file I/O
    # ==================================================================
    def open_file(self):
        path, _ = QFileDialog.getOpenFileName(
            self, "Open mesh file", DEMO_DIR,
            "Grid Builder files (*.dig *.gen *.grd);;"
            "2D meshes (*.2dm);;All files (*)")
        if not path:
            return
        try:
            ext = os.path.splitext(path)[1].lower()
            if ext == ".dig":
                grid = iofmt.read_dig(path)
            elif ext == ".gen":
                grid = iofmt.read_gendat(path)
            elif ext == ".2dm":
                grid = iofmt.read_2dm(path)
            elif ext in (".grd",):
                grid = iofmt.read_grid_binary(path[:-4])
            else:
                # fall back to .dig
                grid = iofmt.read_dig(path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Open failed", str(exc))
            return
        self._file_path = path
        self._set_grid(grid)
        self._log(f"Loaded {path}")
        self._log(f"  nodes={grid.nn} elements={grid.ne} areas={grid.area}")

    def save_mesh(self):
        if not self.grid.nn:
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save mesh", DEMO_DIR,
            "Grid Builder .gen (*.gen);;.dig area (*.dig);;All files (*)")
        if not path:
            return
        ext = os.path.splitext(path)[1].lower()
        try:
            if ext == ".dig":
                iofmt.write_dig(self.grid, path)
            else:
                iofmt.save_gendat(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Save failed", str(exc))
            return
        self._log(f"Saved {path}")

    def save_2dm(self):
        if not self.grid.nn:
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Export .2dm (GMS)", DEMO_DIR, "GMS mesh (*.2dm)")
        if not path:
            return
        try:
            iofmt.write_2dm(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Export failed", str(exc))
            return
        self._log(f"Exported {path}")

    # ------------------------------------------------------------------
    # file menu: import / export / data-file slots
    # ------------------------------------------------------------------
    def _require_grid(self, msg="Load a grid first.") -> bool:
        if not self.grid or self.grid.nn == 0:
            QMessageBox.information(self, "pygridbldr", msg)
            return False
        return True

    def import_imp(self):
        path, _ = QFileDialog.getOpenFileName(
            self, "Import lists (.imp)", DEMO_DIR, "List files (*.imp)")
        if not path:
            return
        try:
            grid = ascii_io.import_imp_file(path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Import failed", str(exc))
            return
        self._set_grid(grid)
        self._file_path = path
        self._log(f"Imported {path}: {grid.nn} nodes, {grid.ne} elements")

    def import_2dm(self):
        path, _ = QFileDialog.getOpenFileName(
            self, "Import GMS .2dm", DEMO_DIR, "GMS mesh (*.2dm)")
        if not path:
            return
        try:
            grid = iofmt.read_2dm(path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Import failed", str(exc))
            return
        self._set_grid(grid)
        self._file_path = path
        self._log(f"Imported {path}: {grid.nn} nodes, {grid.ne} elements")

    def import_ascii(self):
        path, _ = QFileDialog.getOpenFileName(
            self, "Import .grd.ascii family", DEMO_DIR,
            "Grid Builder ascii (*.grd.ascii)")
        if not path:
            return
        try:
            prefix = path[:-len(".grd.ascii")]
            grid = ascii_io.import_all_ascii(prefix)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Import failed", str(exc))
            return
        self._set_grid(grid)
        self._file_path = path
        self._log(f"Imported ascii family {prefix}: "
                  f"{grid.nn} nodes, {grid.ne} elements")

    def import_binary(self):
        path, _ = QFileDialog.getOpenFileName(
            self, "Import .grd binary", DEMO_DIR,
            "Grid Builder binary (*.grd)")
        if not path:
            return
        try:
            prefix = path[:-len(".grd")]
            grid = iofmt.read_grid_binary(prefix)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Import failed", str(exc))
            return
        self._set_grid(grid)
        self._file_path = path
        self._log(f"Imported binary grid {prefix}: "
                  f"{grid.nn} nodes, {grid.ne} elements")

    def import_overlay(self):
        path, _ = QFileDialog.getOpenFileName(
            self, "Import overlay", DEMO_DIR, "Overlay files (*.ovr *.dig)")
        if not path:
            return
        try:
            self._overlay = ovr_mod.read_overlay(path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Import failed", str(exc))
            return
        self._log(f"Overlay {path}: {self._overlay.nlists} lists")

    # ------------------------------------------------------------------
    # shapefile import (boundary / stream)
    # ------------------------------------------------------------------
    def _shp_prompt(self, what, ext="*.shp *.gpkg *.geojson *.json"):
        return QFileDialog.getOpenFileName(
            self, f"Import {what} shapefile", DEMO_DIR,
            f"GIS files ({ext});;All files (*)")

    def import_shp_boundary(self):
        path, _ = self._shp_prompt("boundary")
        if not path:
            return
        try:
            import geopandas as gpd
            from ..core import shp_io
            gdf = gpd.read_file(path)
            grid, epsg = shp_io.boundary_to_grid(gdf, progress=None)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Import failed", str(exc))
            return
        self._set_grid(grid)
        self._file_path = None
        self._log(f"Imported boundary {path}: {grid.nn} nodes, "
                  f"{grid.area} areas" +
                  (f" (projected EPSG:{epsg})" if epsg else ""))
        self._log("Press Ctrl+G to generate the mesh")

    def import_shp_stream(self):
        if not self.grid or self.grid.nn == 0:
            QMessageBox.information(
                self, "Import stream",
                "Load a boundary shapefile (File > Import > Shapefile "
                "boundary) first, or use 'boundary + stream'.")
            return
        path, _ = self._shp_prompt("stream/river")
        if not path:
            return
        try:
            import geopandas as gpd
            from ..core import shp_io
            from ..core import cuts
            gdf = gpd.read_file(path)
            lines, _ = shp_io.stream_to_cuts(gdf)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Import failed", str(exc))
            return
        try:
            n = shp_io.apply_cuts(self.grid, lines)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Apply stream failed", str(exc))
            return
        self.view.set_grid(self.grid)
        self._log(f"Imported stream {path}: {len(lines)} line(s), "
                  f"{n} boundary intercept(s)")
        self._log("Press Ctrl+G to generate the mesh")

    def import_shp_both(self):
        path, _ = self._shp_prompt("boundary")
        if not path:
            return
        spath, _ = self._shp_prompt("stream/river")
        if not spath:
            return
        try:
            import geopandas as gpd
            from ..core import shp_io
            bdf = gpd.read_file(path)
            sdf = gpd.read_file(spath)
            grid, epsg, cuts = shp_io.build_with_stream(
                bdf, sdf, progress=None)
            n = shp_io.apply_cuts(grid, cuts)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Import failed", str(exc))
            return
        self._set_grid(grid)
        self._file_path = None
        self._log(f"Imported boundary+stream {path}: {grid.nn} nodes, "
                  f"{grid.area} areas, {len(cuts)} stream line(s), "
                  f"{n} intercept(s)" +
                  (f" (EPSG:{epsg})" if epsg else ""))
        self._log("Press Ctrl+G to generate the mesh")

    def export_all_ascii(self):
        if not self._require_grid():
            return
        prefix, _ = QFileDialog.getSaveFileName(
            self, "Export grid to ascii family", DEMO_DIR, "prefix (*)")
        if not prefix:
            return
        try:
            files = ascii_io.save_all_ascii(self.grid, prefix)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Export failed", str(exc))
            return
        self._log(f"Wrote ascii family: {', '.join(os.path.basename(f) for f in files)}")

    def export_tecplot(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Export Tecplot", DEMO_DIR, "Tecplot files (*.tec.dat *.dat)")
        if not path:
            return
        try:
            iofmt.write_tecplot(self.grid, path,
                                prop=self.grid.nprop or None)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Export failed", str(exc))
            return
        self._log(f"Wrote Tecplot {path}")

    def export_grok(self):
        if not self._require_grid():
            return
        prefix, _ = QFileDialog.getSaveFileName(
            self, "Write HydroGeoSphere .grok inputs", DEMO_DIR, "prefix (*)")
        if not prefix:
            return
        try:
            p = iofmt.write_grok(self.grid, prefix)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Export failed", str(exc))
            return
        self._log(f"Wrote HydroGeoSphere input {p}")

    def export_overlay(self):
        if self._overlay is None:
            QMessageBox.information(self, "Export", "No overlay loaded.")
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Write overlay", DEMO_DIR, "Overlay files (*.ovr)")
        if not path:
            return
        try:
            self._overlay.write(path, tag=False)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Export failed", str(exc))
            return
        self._log(f"Wrote overlay {path}")

    def export_overlay_tagged(self):
        if self._overlay is None:
            QMessageBox.information(self, "Export", "No overlay loaded.")
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Write tagged overlay", DEMO_DIR, "Overlay files (*.ovr)")
        if not path:
            return
        try:
            self._overlay.write(path, tag=True)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Export failed", str(exc))
            return
        self._log(f"Wrote tagged overlay {path}")

    def import_field_data(self):
        path, _ = QFileDialog.getOpenFileName(
            self, "Load field data (.fld)", DEMO_DIR, "Field data (*.fld)")
        if not path:
            return
        try:
            self._field_data = fielddata.FieldData.load(path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Load failed", str(exc))
            return
        self._log(f"Field data {path}: {self._field_data.npoints} points")

    def import_raster(self):
        path, _ = QFileDialog.getOpenFileName(
            self, "Load raster (.asc)", DEMO_DIR, "ArcGIS raster (*.asc)")
        if not path:
            return
        try:
            self._raster = raster.Raster.load(path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Load failed", str(exc))
            return
        self._log(f"Raster {path}: {self._raster.ncols}x{self._raster.nrows}")

    def import_raster_e00(self):
        path, _ = QFileDialog.getOpenFileName(
            self, "Load raster (.e00)", DEMO_DIR, "Raster interchange (*.e00)")
        if not path:
            return
        try:
            self._raster = raster.Raster.load_e00(path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Load failed", str(exc))
            return
        self._log(f"Raster {path}: {self._raster.ncols}x{self._raster.nrows}")

    def _save_nprop(self, binary):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save nprop", DEMO_DIR,
            "nprop file (*.nprop *.*)")
        if not path:
            return
        try:
            if binary:
                ascii_io.save_nprop_binary(self.grid, path)
            else:
                ascii_io.save_nprop_ascii(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Save failed", str(exc))
            return
        self._log(f"Saved nprop to {path}")

    def save_nprop_ascii(self):
        self._save_nprop(False)

    def save_nprop_binary(self):
        self._save_nprop(True)

    def save_nprop_gms_scalar(self):
        if not self._require_grid():
            return
        name, ok = QInputDialog.getText(
            self, "Save nprop to GMS scalar", "Dataset name:",
            text="nprop")
        if not ok:
            return
        name = name.strip() or "nprop"
        path, _ = QFileDialog.getSaveFileName(
            self, "Save nprop to GMS scalar (.scl)", DEMO_DIR,
            "GMS scalar file (*.scl)")
        if not path:
            return
        try:
            out = ascii_io.gms_scalar_path(
                os.path.splitext(path)[0], name) \
                if not path.lower().endswith(".scl") else path
            ascii_io.save_nprop_gms_scalar(self.grid, out, name=name)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Save nprop to GMS scalar",
                                 str(exc))
            return
        self._log(f"Saved nprop as GMS scalar '{name}' to {out}")

    def _save_eprop(self, binary):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save eprop", DEMO_DIR, "eprop file (*.eprop *.*)")
        if not path:
            return
        try:
            if binary:
                ascii_io.save_eprop_binary(self.grid, path)
            else:
                ascii_io.save_eprop_ascii(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Save failed", str(exc))
            return
        self._log(f"Saved eprop to {path}")

    def save_eprop_ascii(self):
        self._save_eprop(False)

    def save_eprop_binary(self):
        self._save_eprop(True)

    def save_nch_ascii(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save chosen nodes", DEMO_DIR, "chosen file (*.nch *.*)")
        if not path:
            return
        try:
            ascii_io.save_nch_ascii(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Save failed", str(exc))
            return
        self._log(f"Saved chosen nodes to {path}")

    def save_sch_ascii(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save chosen segments", DEMO_DIR,
            "chosen segments file (*.sch *.*)")
        if not path:
            return
        try:
            ascii_io.save_sch_ascii(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Save failed", str(exc))
            return
        self._log(f"Saved chosen segments to {path}")

    def load_nprop(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Read nprop", DEMO_DIR, "nprop file (*.nprop *.*)")
        if not path:
            return
        try:
            name = ascii_io.read_nprop_ascii(self.grid, path)
        except Exception:
            try:
                name = ascii_io.read_nprop_binary(self.grid, path)
            except Exception as exc:        # noqa: BLE001
                QMessageBox.critical(self, "Read failed", str(exc))
                return
        self._log(f"Read nprop '{name}' from {path}")

    def load_nprop_gms_scalar(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Read nprop from GMS scalar (.scl)", DEMO_DIR,
            "GMS scalar file (*.scl)")
        if not path:
            return
        try:
            name = ascii_io.read_gms_scalar(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Read GMS scalar", str(exc))
            return
        self.view.set_selected_nodes(
            [i for i in range(1, self.grid.nn + 1)
             if self.grid.node_flag[i - 1] & (1 << iofmt.CHOSEN)])
        self._refresh_grid(f"Read nprop '{name}' from GMS scalar {path}")

    def import_node_elevations_csv(self):
        """Set node elevations (nprop) from a ``nodeID,BEDelevation``
        csv file (nd.f90 Elevation_from_node_list)."""
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Import node elevations from CSV", DEMO_DIR,
            "CSV node elevations (*.csv)")
        if not path:
            return
        try:
            n = ascii_io.elevation_from_node_list(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Node elevations", str(exc))
            return
        self._refresh_grid(f"Read {n} node elevations from CSV {path}")

    def load_eprop(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Read eprop", DEMO_DIR, "eprop file (*.eprop *.*)")
        if not path:
            return
        try:
            name = ascii_io.read_eprop_ascii(self.grid, path)
        except Exception:
            try:
                name = ascii_io.read_eprop_binary(self.grid, path)
            except Exception as exc:        # noqa: BLE001
                QMessageBox.critical(self, "Read failed", str(exc))
                return
        self._log(f"Read eprop '{name}' from {path}")

    def load_nch(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Read chosen nodes", DEMO_DIR, "chosen file (*.nch *.*)")
        if not path:
            return
        try:
            name = ascii_io.read_nch_ascii(self.grid, path)
        except Exception:
            try:
                name = ascii_io.read_nch_binary(self.grid, path)
            except Exception as exc:        # noqa: BLE001
                QMessageBox.critical(self, "Read failed", str(exc))
                return
        self.view.set_selected_nodes(
            [i for i in range(1, self.grid.nn + 1)
             if self.grid.node_flag[i - 1] & (1 << iofmt.CHOSEN)])
        self._log(f"Read chosen nodes '{name}' from {path}")

    def load_sch_ascii(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Read chosen segments", DEMO_DIR,
            "chosen segments file (*.sch *.*)")
        if not path:
            return
        try:
            name = ascii_io.read_sch_ascii(self.grid, path)
        except Exception:
            try:
                name = ascii_io.read_sch_binary(self.grid, path)
            except Exception as exc:        # noqa: BLE001
                QMessageBox.critical(self, "Read failed", str(exc))
                return
        self.view.set_selected_nodes(
            [i for i in range(1, self.grid.nn + 1)
             if self.grid.node_flag[i - 1] & (1 << iofmt.CHOSEN)])
        self.view.mark_dirty(); self.view.update()
        self._log(f"Read chosen segments '{name}' from {path}")

    # ------------------------------------------------------------------
    # edit menu: selection / mesh / node / element / field / raster /
    # wells / bc slots
    # ------------------------------------------------------------------
    def _chosen_nodes(self):
        return list(self.view.selected_nodes())

    def _chosen_elems(self):
        return list(self.view.selected_elements())

    def expand_n_chosen(self):
        if not self._require_grid():
            return
        try:
            added = editing.expand_n_chosen(self.grid)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Expand chosen nodes", str(exc))
            return
        self.view.set_selected_nodes(
            [i for i in range(1, self.grid.nn + 1)
             if self.grid.node_flag[i - 1] & (1 << iofmt.CHOSEN)])
        self._refresh_grid(f"Expanded chosen nodes ({added} new)")

    def expand_e_chosen(self):
        if not self._require_grid():
            return
        try:
            added = editing.expand_e_chosen(self.grid)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Expand chosen elements", str(exc))
            return
        elems = [i for i, f in enumerate(self.grid.elem_flag, 1)
                 if f & (1 << iofmt.CHOSEN)] if self.grid.elem_flag else []
        self.view.set_selected_elements(elems)
        self._refresh_grid(f"Expanded chosen elements ({added} new)")

    def set_bc_1(self):
        nodes = self._chosen_nodes()
        if not nodes:
            QMessageBox.information(self, "BC", "Select nodes first (right-click).")
            return
        val, ok = QInputDialog.getDouble(self, "1st-type bc", "Head / value:", 0.0)
        if not ok:
            return
        bc.set_first(self.grid, nodes, val)
        self.view.mark_dirty(); self.view.update()
        self._log(f"Set 1st-type bc ({val}) on {len(nodes)} nodes")

    def set_bc_2(self):
        nodes = self._chosen_nodes()
        if not nodes:
            QMessageBox.information(self, "BC", "Select nodes first (right-click).")
            return
        val, ok = QInputDialog.getDouble(self, "2nd-type bc", "Flux:", 0.0)
        if not ok:
            return
        bc.set_second(self.grid, nodes, val)
        self.view.mark_dirty(); self.view.update()
        self._log(f"Set 2nd-type bc ({val}) on {len(nodes)} nodes")

    def set_bc_3(self):
        nodes = self._chosen_nodes()
        if not nodes:
            QMessageBox.information(self, "BC", "Select nodes first (right-click).")
            return
        val, ok = QInputDialog.getDouble(self, "3rd-type bc", "Leakage:", 0.0)
        if not ok:
            return
        bc.set_third(self.grid, nodes, val)
        self.view.mark_dirty(); self.view.update()
        self._log(f"Set 3rd-type bc ({val}) on {len(nodes)} nodes")

    def clear_bc(self):
        if not self._require_grid():
            return
        ch = self._chosen_nodes()
        bc.clear_chosen_bc(self.grid, ch or None)
        self.view.mark_dirty(); self.view.update()
        self._log(f"Cleared bc on nodes {' '.join(map(str, ch)) if ch else 'all chosen'}")

    def head_eq_elev(self):
        if not self._require_grid():
            return
        bc.head_to_elev(self.grid)
        self.view.mark_dirty(); self.view.update()
        self._log("Set 1st-type head = elevation (chosen nodes)")

    def head_eq_nprop(self):
        if not self._require_grid():
            return
        bc.head_to_nprop(self.grid)
        self.view.mark_dirty(); self.view.update()
        self._log("Set 1st-type head = nodal property (chosen nodes)")

    def set_bnode_types(self):
        if not self._require_grid():
            return
        try:
            bc.set_bnode_types(self.grid)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Boundary node types", str(exc))
            return
        self.view.mark_dirty(); self.view.update()
        self._log("Reset boundary node types from boundary lists")

    def _refresh_grid(self, msg):
        self._update_stats()
        self.view.mark_dirty()
        self.view._rebuild()
        self.view.update()
        self._log(msg)

    def trim_elems(self):
        if not self._require_grid():
            return
        elems = self._chosen_elems()
        if not elems:
            QMessageBox.information(self, "Trim", "Select elements first (left/marquee).")
            return
        editing.trim_elements(self.grid, [e + 1 for e in elems])
        self.view.clear_selection()
        self._refresh_grid(f"Trimmed {len(elems)} elements")

    def refine_elems(self):
        if not self._require_grid():
            return
        elems = self._chosen_elems()
        if not elems:
            QMessageBox.information(self, "Refine", "Select elements first.")
            return
        editing.refine_elements(self.grid, [e + 1 for e in elems])
        self.view.clear_selection()
        self._refresh_grid(f"Refined {len(elems)} elements -> {self.grid.ne} elements")

    def split_mesh_selected(self):
        """Split the mesh along a continuous line of chosen segments
        (segs.f90 split_mesh): the user selects an ordered line of
        nodes (>= 3); consecutive pairs form the wall."""
        if not self._require_grid():
            return
        nodes = self._chosen_nodes()
        if len(nodes) < 3:
            QMessageBox.information(
                self, "Split mesh",
                "Select at least 3 chain nodes first (right-click).")
            return
        wall = [(nodes[i] + 1, nodes[i + 1] + 1)
                for i in range(len(nodes) - 1)]
        try:
            n = editing.split_mesh(self.grid, wall)
        except ValueError as exc:
            QMessageBox.critical(self, "Split mesh", str(exc))
            return
        self.view.clear_selection()
        self._refresh_grid(
            f"Split mesh along {len(wall)} segments: created "
            f"{n} duplicate node(s)")

    def cseg_length(self):
        """Report total length/count of the chosen segments
        (segs.f90 cseg_length)."""
        if not self._require_grid():
            return
        total, n = editing.cseg_length(self.grid)
        self._log(f"Chosen length is {total:.5g} in {n} segments")

    def seg_path(self):
        """Toggle the chosen segments along the greedy nearest path
        between the first and last chosen nodes (tog_s_line, segs.f90)."""
        if not self._require_grid():
            return
        nodes = self._chosen_nodes()
        if len(nodes) < 2:
            QMessageBox.information(
                self, "Segment path",
                "Select at least 2 chain nodes first (right-click).")
            return
        path = editing.seg_path(
            self.grid, nodes[0] + 1, nodes[-1] + 1, toggle=True)
        self.view.mark_dirty(); self.view.update()
        self._log(f"Toggled segment path through {len(path)} node(s)")

    def refine_boundary(self):
        """Subdivide selected boundary segments to a target size
        (gen.f90 refine_boundary)."""
        if not self._require_grid():
            return
        nodes = self._chosen_nodes()
        if len(nodes) < 2:
            QMessageBox.information(
                self, "Refine boundary",
                "Chose at least 2 boundary nodes first (right-click).")
            return
        val, ok = QInputDialog.getDouble(
            self, "Refine boundary", "Element length:", 200.0, 1.0)
        if not ok:
            return
        try:
            n = generator.refine_boundary(self.grid, elength=val)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Refine boundary", str(exc))
            return
        self.view.clear_selection()
        self._refresh_grid(f"Refined boundary: inserted {n} new node(s)")

    def apply_cuts_gen(self):
        """Apply any cut (addline) lines from a .gen file to the current
        grid's area boundaries (cuts.f90 process_gen_file)."""
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Apply cuts from .GEN", DEMO_DIR,
            "GRID BUILDER .gen (*.gen);;All files (*)")
        if not path:
            return
        before = self.grid.area
        try:
            n = cuts_mod.process_gen_file(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Apply cuts", str(exc))
            return
        if n == 0:
            QMessageBox.information(
                self, "Apply cuts",
                "No cut lines found in that .gen file.")
            return
        self._refresh_grid(
            f"Applied cuts from {os.path.basename(path)}: "
            f"{n} intercept(s), areas {before} -> {self.grid.area}")

    def relax_grid(self):
        if not self._require_grid():
            return
        n = checks.relax_grid(self.grid)
        self._refresh_grid(f"Relaxed grid: {n} nodes moved")

    def relax_chosen(self):
        if not self._require_grid():
            return
        ch = self._chosen_nodes()
        if not ch:
            QMessageBox.information(self, "Relax", "Select nodes first.")
            return
        n = checks.relax_chosen(self.grid, [c + 1 for c in ch])
        self._refresh_grid(f"Relaxed {n} chosen nodes")

    def move_node(self):
        if not self._require_grid():
            return
        nodes = self._chosen_nodes()
        if not nodes:
            QMessageBox.information(self, "Move", "Select nodes first (right-click).")
            return
        node = nodes[0] + 1     # 1-based
        x, ok = QInputDialog.getDouble(self, "Move node", "New x:", self.grid.x[node - 1])
        if not ok:
            return
        y, ok = QInputDialog.getDouble(self, "Move node", "New y:", self.grid.y[node - 1])
        if not ok:
            return
        editing.move_node(self.grid, node, x, y)
        self._refresh_grid(f"Moved node {node} to ({x}, {y})")

    def delete_valency4(self):
        if not self._require_grid():
            return
        deleted = checks.delete_valency4(self.grid)
        self._refresh_grid(f"Deleted {len(deleted)} 4-connected nodes")

    def relax_nprop(self):
        if not self._require_grid():
            return
        ch = self._chosen_nodes()
        editing.nprop_relax(self.grid, [c + 1 for c in ch] or None)
        self._refresh_grid("Relaxed nprop surface")

    def normalize_origin(self):
        if not self._require_grid():
            return
        editing.normalize_origin(self.grid)
        self._refresh_grid("Translated grid so (xmin,ymin) = (0,0)")

    def assign_nprop(self):
        if not self._require_grid():
            return
        nodes = self._chosen_nodes()
        if not nodes:
            QMessageBox.information(self, "Assign nprop", "Select nodes first.")
            return
        val, ok = QInputDialog.getDouble(self, "Assign nprop", "Value:", 0.0)
        if not ok:
            return
        editing.assign_nprop(self.grid, [n + 1 for n in nodes], val)
        self._refresh_grid(f"Assigned nprop={val} to {len(nodes)} nodes")

    def transform_nprop(self):
        if not self._require_grid():
            return
        nodes = self._chosen_nodes()
        if not nodes:
            QMessageBox.information(self, "Transform nprop", "Select nodes first.")
            return
        if not self.grid.nprop:
            QMessageBox.information(self, "Transform nprop", "No nprop data.")
            return
        ops = ["add", "subtract", "multiply", "divide", "log", "exp", "pow"]
        op, ok = QInputDialog.getItem(self, "Transform nprop", "Operation:", ops, 0, False)
        if not ok:
            return
        const, ok = QInputDialog.getDouble(self, "Transform nprop", "Constant:", 0.0)
        if not ok:
            return
        editing.transform_nprop(self.grid, [n + 1 for n in nodes], op, const)
        self._refresh_grid(f"Applied nprop transform '{op}' to {len(nodes)} nodes")

    def transform_nprop_idw(self):
        # keeps the nearest-nodes averaging as a convenience
        if not self.grid.nprop or not self.grid.nn:
            QMessageBox.information(self, "Transform nprop", "No nprop data.")
            return
        editing.nprop_relax(self.grid)
        self._refresh_grid("Smoothed nprop (inverse-distance averaging)")

    def nprop_from_eprop(self):
        if not self._require_grid():
            return
        editing.nprop_from_eprop(self.grid)
        self._refresh_grid("nprop = avg(eprop) per node")

    def eprop_from_nprop(self):
        if not self._require_grid():
            return
        editing.eprop_from_nprop(self.grid)
        self._refresh_grid("eprop = avg(nprop) per element")

    def eprop_from_area(self):
        if not self._require_grid():
            return
        editing.eprop_from_area(self.grid)
        self._refresh_grid("eprop = element area number")

    def area_from_eprop(self):
        if not self._require_grid():
            return
        try:
            editing.area_from_eprop(self.grid)
        except ValueError as exc:
            QMessageBox.critical(self, "area from eprop", str(exc))
            return
        self._refresh_grid("Element area numbers set from eprop")

    def assign_eprop(self):
        if not self._require_grid():
            return
        elems = self._chosen_elems()
        if not elems:
            QMessageBox.information(self, "Assign eprop", "Select elements first.")
            return
        val, ok = QInputDialog.getDouble(self, "Assign eprop", "Value:", 0.0)
        if not ok:
            return
        editing.assign_eprop(self.grid, [e + 1 for e in elems], val)
        self._refresh_grid(f"Assigned eprop={val} to {len(elems)} elements")

    def transform_eprop(self):
        if not self._require_grid():
            return
        elems = self._chosen_elems()
        if not elems:
            QMessageBox.information(self, "Transform eprop", "Select elements first.")
            return
        if not self.grid.eprop:
            QMessageBox.information(self, "Transform eprop", "No eprop data.")
            return
        ops = ["add", "multiply", "log", "exp", "pow"]
        op, ok = QInputDialog.getItem(self, "Transform eprop", "Operation:", ops, 0, False)
        if not ok:
            return
        const, ok = QInputDialog.getDouble(self, "Transform eprop", "Constant:", 1.0)
        if not ok:
            return
        editing.transform_eprop(self.grid, [e + 1 for e in elems], op, const)
        self._refresh_grid(f"Applied eprop transform '{op}' to {len(elems)} elements")

    def max_angle_to_eprop(self):
        if not self._require_grid():
            return
        editing.max_angle_to_eprop(self.grid)
        self._refresh_grid("eprop = max interior angle (deg) per element")

    # ------------------------------------------------------------------
    # Edit/Element/Xtras (el.f90 elem_xtras_menu)
    # ------------------------------------------------------------------
    def nprop_gradient_to_eprop(self):
        if not self._require_grid():
            return
        if not self.grid.nprop:
            QMessageBox.information(self, "Gradient", "No nprop data.")
            return
        editing.nprop_gradient_to_eprop(self.grid)
        self._refresh_grid("eprop = max |grad nprop| along element sides")

    def write_chosen_as_quads(self):
        if not self._require_grid():
            return
        name, ok = QInputDialog.getText(
            self, "Write chosen elements as quads", "Name:", text="chosen")
        if not ok:
            return
        name = name.strip() or "chosen"
        path, _ = QFileDialog.getSaveFileName(
            self, "Save chosen elements as quads",
            DEMO_DIR, "echos file (*.echos *.*)")
        if not path:
            return
        try:
            out = editing.write_chosen_elements_as_quads(
                self.grid, os.path.splitext(path)[0], name=name)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Write chosen elements as quads",
                                 str(exc))
            return
        self._log(f"Wrote chosen elements as quads -> {out}")

    def import_raw_nprop(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Import raw ascii NPROP", DEMO_DIR,
            "raw ascii nprop (raw_ascii_nprop.dat)")
        if not path:
            return
        try:
            editing.read_raw_ascii_nprop(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Import raw ascii NPROP", str(exc))
            return
        self._refresh_grid(f"Imported raw ascii NPROP from {path}")

    def import_raw_eprop(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Import raw ascii EPROP", DEMO_DIR,
            "raw ascii eprop (raw_ascii_eprop.dat)")
        if not path:
            return
        try:
            editing.read_raw_ascii_eprop(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Import raw ascii EPROP", str(exc))
            return
        self._refresh_grid(f"Imported raw ascii EPROP from {path}")

    def load_raw_nprop(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Read raw ascii NPROP", DEMO_DIR,
            "raw ascii nprop (raw_ascii_nprop.dat)")
        if not path:
            return
        try:
            editing.read_raw_ascii_nprop(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Import raw ascii NPROP", str(exc))
            return
        self._refresh_grid(f"Imported raw ascii NPROP from {path}")

    def load_raw_eprop(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Read raw ascii EPROP", DEMO_DIR,
            "raw ascii eprop (raw_ascii_eprop.dat)")
        if not path:
            return
        try:
            editing.read_raw_ascii_eprop(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Import raw ascii EPROP", str(exc))
            return
        self._refresh_grid(f"Imported raw ascii EPROP from {path}")

    # ------------------------------------------------------------------
    # Edit/Node/Xtras
    # ------------------------------------------------------------------
    def ovr2tec_nprop(self):
        if not self._require_grid():
            return
        if not self.grid.nprop:
            QMessageBox.information(self, "Tecplot", "No nprop data.")
            return
        if self._overlay is None:
            QMessageBox.information(self, "Tecplot",
                                    "Load an overlay first (File > Import).")
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save overlay TECPLOT from nprop", DEMO_DIR,
            "tecplot (*.dat)")
        if not path:
            return
        try:
            editing.nprop2ovr2tecplot(self.grid, self._overlay,
                                      prefix="", path=path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Tecplot", str(exc))
            return
        self._log(f"Wrote overlay TECPLOT geometry to {path}")

    def bnd2tec_nprop(self):
        if not self._require_grid():
            return
        if not self.grid.nprop:
            QMessageBox.information(self, "Tecplot", "No nprop data.")
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save boundaries TECPLOT from nprop", DEMO_DIR,
            "tecplot (*.dat)")
        if not path:
            return
        try:
            editing.nprop2bnd2tecplot(self.grid, prefix="", path=path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Tecplot", str(exc))
            return
        self._log(f"Wrote boundaries TECPLOT geometry to {path}")

    def krig_npoints(self):
        if not self._require_grid() or not self._require_field():
            return
        if self._field_data.npoints < 3:
            QMessageBox.information(
                self, "Krig npoints",
                "Number of field data points must be >= 3.")
            return
        node, ok = QInputDialog.getInt(
            self, "Nprop vs npoints", "Node number (1..%d):"
            % self.grid.nn, 1, 1, self.grid.nn)
        if not ok:
            return
        npts = self._field_data.npoints
        path, _ = QFileDialog.getSaveFileName(
            self, "Save krig.npoints.dat", DEMO_DIR, "dat (*.dat)")
        if not path:
            return
        try:
            krige.test_krig_npoints(
                self.grid, self._field_data, npts_start=npts,
                npts_end=max(3, npts % 5 + 5), node=node, path=path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Krig npoints", str(exc))
            return
        self._log(f"Wrote {path} (npoints vs estimate, node {node})")

    def save_node_info(self):
        if not self._require_grid():
            return
        ch = self._chosen_nodes()
        if not ch:
            QMessageBox.information(self, "Node info",
                                    "Select nodes first (right-click).")
            return
        lines = []
        for c in ch:
            info = editing.node_info(self.grid, c + 1)
            lines.append(f"node {info['node']}: x={info['x']:.12g} "
                         f"y={info['y']:.12g} property={info['property']} "
                         f"boundary={info['boundary']} "
                         f"connections={info['nconnections']}")
        path, _ = QFileDialog.getSaveFileName(
            self, "Save node info", DEMO_DIR, "text (*.txt *.*)")
        if not path:
            return
        with open(path, "w") as f:
            f.write("\n".join(lines) + "\n")
        self._log(f"Wrote node info for {len(ch)} nodes to {path}")

    # ------------------------------------------------------------------
    # Edit/Mesh (mesh.f90)
    # ------------------------------------------------------------------
    def area_num_from_gen(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Load .GEN for area numbers", DEMO_DIR, "GEN (*.gen)")
        if not path:
            return
        try:
            editing.area_number_from_gendat(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Area numbers from .GEN", str(exc))
            return
        self._refresh_grid(f"Assigned area numbers from {path}")

    def fit_in_ovr(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Load .OVR to fit into", DEMO_DIR, "OVR (*.ovr *.dig)")
        if not path:
            return
        try:
            ovr = ovr_mod.read_overlay(path)
            nx, okx = QInputDialog.getInt(
                self, "Fit in .OVR", "Number of X nodes:", 10, 2)
            if not okx:
                return
            ny, oky = QInputDialog.getInt(
                self, "Fit in .OVR", "Number of Y nodes:", 10, 2)
            if not oky:
                return
            editing.fit_quads_within_ovr(
                self.grid, ovr, nx, ny,
                number_y_first=True, plan_view=self.grid.plan_view)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Fit in .OVR", str(exc))
            return
        self._refresh_grid(f"Fit rectangular mesh into {path}")

    # ------------------------------------------------------------------
    # File/Export: outer boundary / area dig
    # ------------------------------------------------------------------
    def export_ob_dig(self):
        if not self._require_grid():
            return
        prefix = os.path.join(DEMO_DIR, "prefix")
        path, _ = QFileDialog.getSaveFileName(
            self, "Save outer boundary .dig", DEMO_DIR, "dig (*.dig)")
        if not path:
            return
        try:
            iofmt.write_ob_dig(self.grid, os.path.splitext(path)[0])
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "OB .dig", str(exc))
            return
        self._log(f"Wrote outer boundary .dig to {path}")

    def export_ob_olist(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save ordered node list", DEMO_DIR, "*.*")
        if not path:
            return
        try:
            iofmt.write_ob_ordered_node_list(
                self.grid, os.path.splitext(path)[0])
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "OB ordered node list", str(exc))
            return
        self._log(f"Wrote outer-boundary ordered node list to {path}")

    def export_area_digs(self):
        if not self._require_grid():
            return
        prefix = os.path.join(DEMO_DIR, "area")
        q, _ = QFileDialog.getSaveFileName(
            self, "Save all area boundaries as .dig series",
            prefix, "dig (*.dig)")
        if not q:
            return
        base = os.path.splitext(os.path.basename(q))[0] or "area"
        try:
            paths = iofmt.write_area_dig_series(
                self.grid, prefix=os.path.join(DEMO_DIR, base))
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Area .dig series", str(exc))
            return
        self._log(f"Wrote {len(paths)} area .dig files")

    def export_opendx(self):
        """Export the chosen part of the mesh as OpenDX (.dx),
        nd.f90 surface_to_opendx."""
        if not self._require_grid():
            return
        if not any(self.grid.node_flag[i] & (1 << iofmt.CHOSEN)
                   for i in range(self.grid.nn)):
            QMessageBox.information(
                self, "OpenDX",
                "Select (choose) nodes first - only elements whose "
                "3 nodes are all chosen are written.")
            return
        offx, ok = QInputDialog.getDouble(
            self, "OpenDX export", "X offset (UTM):", 0.0)
        if not ok:
            return
        offy, ok = QInputDialog.getDouble(
            self, "OpenDX export", "Y offset (UTM):", 0.0)
        if not ok:
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Export OpenDX (.dx)", DEMO_DIR, "OpenDX (*.dx)")
        if not path:
            return
        try:
            out = iofmt.write_opendx(self.grid, path, dx=offx, dy=offy)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "OpenDX export", str(exc))
            return
        self._log(f"Wrote OpenDX surface to {out}")

    # ------------------------------------------------------------------
    # Velocity: read evec
    # ------------------------------------------------------------------
    def read_evec_ascii(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Read evec ascii", DEMO_DIR, "evec (*.evec *.*)")
        if not path:
            return
        try:
            name, ev, _ = vector.read_evec_ascii(path)
            if len(ev) != self.grid.ne:
                QMessageBox.warning(self, "evec",
                                    f"File has {len(ev)} vectors but "
                                    f"grid has {self.grid.ne} elements.")
            self._velocity = ev
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Read evec ascii", str(exc))
            return
        self._log(f"Read {len(ev)} vectors '{name}' from {path}")

    def read_evec_binary(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Read evec binary", DEMO_DIR, "evec (*.evec *.*)")
        if not path:
            return
        try:
            name, ev, _ = vector.read_evec_binary(path, self.grid)
            if len(ev) != self.grid.ne:
                QMessageBox.warning(self, "evec",
                                    f"File has {len(ev)} vectors but "
                                    f"grid has {self.grid.ne} elements.")
            self._velocity = ev
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Read evec binary", str(exc))
            return
        self._log(f"Read {len(ev)} vectors '{name}' from {path}")

    # ------------------------------------------------------------------
    # Raster -> fld / tecplot
    # ------------------------------------------------------------------
    def raster_to_fld(self):
        if not self._require_grid() or not self._require_raster():
            return
        if self._field_data is None:
            QMessageBox.information(self, "Raster",
                                    "Load field data first.")
            return
        try:
            raster.raster_to_field_data(self._raster, self._field_data)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Raster to field data", str(exc))
            return
        self._log("Interpolated raster values onto field data points")

    def ovr2tec_raster(self):
        if not self._require_grid() or not self._require_raster():
            return
        if self._overlay is None:
            QMessageBox.information(self, "Raster",
                                    "Load an overlay first.")
            return
        try:
            path = raster.overlay_to_tecplot_from_raster(
                self._raster, self.grid, self._overlay, prefix="")
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Raster tecplot", str(exc))
            return
        self._log(f"Wrote overlay TECPLOT geometry to {path}")

    def fld2tec_raster(self):
        if not self._require_grid() or not self._require_raster():
            return
        if self._field_data is None:
            QMessageBox.information(self, "Raster",
                                    "Load field data first.")
            return
        try:
            path = raster.field_data_to_tecplot_from_raster(
                self._raster, self._field_data, prefix="")
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Raster tecplot", str(exc))
            return
        self._log(f"Wrote field-data TECPLOT geometry to {path}")

    # ------------------------------------------------------------------
    # Tool menu
    # ------------------------------------------------------------------
    def grid_info(self):
        if not self._require_grid():
            return
        stats = editing.grid_statistics(self.grid, self._field_data)
        text = "\n".join(f"{k}: {v}" for k, v in stats.items())
        QMessageBox.information(self, "Grid statistics (Info)", text)

    def distance_est(self):
        if not self._require_grid():
            return
        p1x, ok = QInputDialog.getDouble(self, "Distance", "Point 1 x:")
        if not ok:
            return
        p1y, ok = QInputDialog.getDouble(self, "Distance", "Point 1 y:")
        if not ok:
            return
        p2x, ok = QInputDialog.getDouble(self, "Distance", "Point 2 x:")
        if not ok:
            return
        p2y, ok = QInputDialog.getDouble(self, "Distance", "Point 2 y:")
        if not ok:
            return
        d = editing.pt2pt_distance(p1x, p1y, p2x, p2y)
        self._log(f"Distance between ({p1x}, {p1y}) and ({p2x}, {p2y}) "
                  f"= {d:.6g}")
        QMessageBox.information(self, "Distance",
                                f"Distance = {d:.6g}")

    # ------------------------------------------------------------------
    # Generate menu (winlaf.f90 generate_menu -> simplegen)
    # ------------------------------------------------------------------
    def _set_generated(self, grid, msg):
        self._set_grid(grid)
        self._file_path = None
        self._field_data = None
        self._raster = None
        self._velocity = None
        self._log(msg)

    def gen_rectangular(self):
        """Rectangular uniform grid (gen.f90 rect_gen / simplegen)."""
        msgs = ["title", "x min", "x max", "y min", "y max",
                "n nodes in X", "n nodes in Y"]
        vals = []
        idx = 0
        title, ok = QInputDialog.getText(self, "Rectangular grid", "title:")
        if not ok:
            return
        for label, default in [("x min", "0"), ("x max", "100"),
                               ("y min", "0"), ("y max", "100"),
                               ("n nodes in X", "5"),
                               ("n nodes in Y", "5")]:
            v, ok = QInputDialog.getText(self, "Rectangular grid",
                                         f"{label}:", text=default)
            if not ok:
                return
            try:
                vals.append(float(v) if label.startswith("n ") is False
                            else int(v))
            except Exception:
                vals.append(default)
        xmin, xmax, ymin, ymax = vals[0], vals[1], vals[2], vals[3]
        nx, ny = int(vals[4]), int(vals[5])
        try:
            out = simplegen.rectangular_grid(title or "rectangular",
                                             xmin, xmax, ymin, ymax,
                                             nx, ny)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Rectangular grid", str(exc))
            return
        self._set_generated(out, f"Generated rectangular grid: "
                                  f"{out.nn} nodes, {out.ne} elements")

    def gen_rect_variable(self):
        """Rectangular grid with variable spacing from a .GLINES file."""
        path, _ = QFileDialog.getOpenFileName(
            self, "Rectangular variable grid", DEMO_DIR,
            "Grid lines (*.glines *.GLINES);;All files (*)")
        if not path:
            return
        try:
            xs, ys = simplegen.read_glines(path)
            out = simplegen.rectangular_variable_grid(
                os.path.basename(path), xs, ys)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Rectangular variable grid",
                                 str(exc))
            return
        self._set_generated(out, f"Generated variable grid from {path}: "
                                  f"{out.nn} nodes, {out.ne} elements")

    def gen_wedge(self):
        """Wedge (radial) grid (gen.f90 wedge_gen / simplegen)."""
        title, ok = QInputDialog.getText(self, "Wedge grid", "title:",
                                         text="wedge")
        if not ok:
            return
        fields = [("inner radius", "1.0"), ("outer radius", "10.0"),
                  ("theta min (deg)", "0"), ("theta max (deg)", "90"),
                  ("n radial", "5"), ("n arc", "5")]
        vals = []
        for label, default in fields:
            v, ok = QInputDialog.getText(self, "Wedge grid",
                                         f"{label}:", text=default)
            if not ok:
                return
            vals.append(v)
        try:
            out = simplegen.wedge_grid(
                title, float(vals[0]), float(vals[1]),
                float(vals[2]), float(vals[3]),
                int(vals[4]), int(vals[5]))
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Wedge grid", str(exc))
            return
        self._set_generated(out, f"Generated wedge grid: {out.nn} nodes, "
                                  f"{out.ne} elements")

    def gen_layered(self):
        """Layered cross-section grid (gen.f90 layer_gen)."""
        title, ok = QInputDialog.getText(self, "Layered grid", "title:",
                                         text="layered")
        if not ok:
            return
        npts_s, ok = QInputDialog.getText(self, "Layered grid",
                                          "nodes per layer (comma list):",
                                          text="3,3")
        if not ok:
            return
        nlay_s, ok = QInputDialog.getText(self, "Layered grid",
                                          "number of layers:", text="2")
        if not ok:
            return
        cps_s, ok = QInputDialog.getText(
            self, "Layered grid",
            "control points [x base t1 t2 (dx)] - one per line, "
            "comma-separated:", text="0,0,10,20; 100,0,12,22")
        if not ok:
            return
        try:
            npts = [int(x) for x in npts_s.replace(";", ",").split(",") if x]
            nlay = int(nlay_s)
            cps = []
            for chunk in cps_s.split(";"):
                toks = [float(t) for t in chunk.strip().split(",") if t]
                if len(toks) >= 3 + nlay - 1:
                    cps.append(toks)
            out = simplegen.layered_grid(title or "layered", cps, npts, nlay)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Layered grid", str(exc))
            return
        self._set_generated(out, f"Generated layered grid: {out.nn} nodes, "
                                  f"{out.ne} elements")

    # ------------------------------------------------------------------
    # Node / Element / Segment info and optimise
    # ------------------------------------------------------------------
    def optimize_bandwidth(self):
        """Renumber nodes to minimise the matrix bandwidth
        (gridbldr.f90 optimize_grid -> connections)."""
        if not self._require_grid():
            return
        if self.grid.ne == 0:
            QMessageBox.information(self, "Optimize",
                                    "No elements to optimise.")
            return
        b0 = connections.bandwidth(self.grid)
        try:
            perm = connections.optimize_bandwidth(self.grid)
            connections.apply_renumbering(self.grid, perm)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Optimize", str(exc))
            return
        b1 = connections.bandwidth(self.grid)
        self._refresh_grid(f"Optimized bandwidth {b0} -> {b1}")

    def element_info(self):
        """Show information on the first selected element
        (el.f90 show_element)."""
        if not self._require_grid():
            return
        elems = self._chosen_elems()
        if not elems:
            QMessageBox.information(self, "Element info",
                                    "Select an element first.")
            return
        e = elems[0] + 1
        a, b, c = self.grid.in_[e - 1]
        xc, yc = editing.element_centroid(self.grid, e)
        info = (f"Element {e}\n"
                f"Nodes: {a}, {b}, {c}\n"
                f"Area: {self.grid.el_area[e-1]}\n"
                f"eprop: {self.grid.eprop[e-1]:.6g}\n"
                f"centroid: ({xc:.4g}, {yc:.4g})")
        if self.grid.elem_flag and e <= len(self.grid.elem_flag):
            info += f"\nflags: {self.grid.elem_flag[e-1]}"
        QMessageBox.information(self, "Element info", info)

    def segment_info(self):
        """Show information on the chosen segments (segs.f90 show_seg)."""
        if not self._require_grid():
            return
        segs = self.grid.edge_segments()
        if len(self.grid.seg_flag) != len(segs):
            QMessageBox.information(self, "Segment info",
                                    "No segments are chosen.")
            return
        bit = 1 << iofmt.CHOSEN
        chosen = [i for i, f in enumerate(self.grid.seg_flag)
                  if f & bit]
        if not chosen:
            QMessageBox.information(self, "Segment info",
                                    "No segments are chosen.")
            return
        lines = []
        for i in chosen[:50]:
            n1, n2, e1, e2 = segs[i]
            x1, y1 = self.grid.x[n1-1], self.grid.y[n1-1]
            x2, y2 = self.grid.x[n2-1], self.grid.y[n2-1]
            d = math.hypot(x1-x2, y1-y2)
            lines.append(f"seg {i+1}: ({n1},{n2}) len={d:.4g} "
                         f"el=({e1},{e2})")
        if len(chosen) > 50:
            lines.append(f"... and {len(chosen)-50} more")
        QMessageBox.information(
            self, "Segment info",
            f"{len(chosen)} chosen segment(s):\n" + "\n".join(lines))

    def seg2_cnodes(self):
        """Make chosen nodes from chosen segments (segs.f90 seg2_cnodes).

        Every node that lies on a chosen segment becomes chosen.
        """
        if not self._require_grid():
            return
        segs = self.grid.edge_segments()
        if len(self.grid.seg_flag) != len(segs):
            QMessageBox.information(self, "Make chosen nodes",
                                    "No segments are chosen.")
            return
        bit = 1 << iofmt.CHOSEN
        node_set = set()
        cnt = 0
        for i, (q, r, _e1, _e2) in enumerate(segs):
            if self.grid.seg_flag[i] & bit:
                node_set.add(q)
                node_set.add(r)
                cnt += 1
        for n in node_set:
            self.grid.node_flag[n - 1] |= bit
        self.view.set_selected_nodes(
            [n - 1 for n in sorted(node_set)])
        self._refresh_grid(f"Chose nodes from {cnt} segments "
                           f"({len(node_set)} nodes)")

    # ------------------------------------------------------------------
    # Raster: Save / Kill / Show (dem.f90 raster_menu)
    # ------------------------------------------------------------------
    def save_raster(self):
        if not self._require_raster():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save raster", DEMO_DIR,
            "ASCII raster (*.asc);;ESRI e00 (*.e00);;All files (*)")
        if not path:
            return
        try:
            if path.lower().endswith(".e00"):
                self._raster.save_e00(path)
            else:
                self._raster.save(path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Save raster", str(exc))
            return
        self._log(f"Saved raster to {path}")

    def kill_raster(self):
        if not self._require_raster():
            return
        self._raster = None
        self._log("Removed raster")

    def show_raster(self):
        """Log raster extents / sample values (dem.f90 show_raster)."""
        if not self._require_raster():
            return
        r = self._raster
        self._log(f"Raster: {r.ncols} x {r.nrows} cells, "
                  f"x [{r.xll:.4g}, {r.xmax:.4g}], "
                  f"y [{r.yll:.4g}, {r.ymax:.4g}]")
        if getattr(r, "name", None):
            self._log(f"  name: {r.name}")

    # ------------------------------------------------------------------
    # Wells: Show potential well locations (well.f90 show_wells)
    # ------------------------------------------------------------------
    def show_wells(self):
        """List and mark the wells from a .wel file on the mesh."""
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Show potential well locations", DEMO_DIR,
            "Well files (*.wel);;All files (*)")
        if not path:
            return
        try:
            esize, wl = wells.read_wells(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Show wells", str(exc))
            return
        # highlight the well nodes
        node_indices = [n - 1 for _, _, n in wl]
        self.view.set_selected_nodes(node_indices)
        webit = 1 << iofmt.WELL
        flagged = sum(1 for n in set(node_indices)
                      if n < self.grid.nn and
                      self.grid.node_flag[n] & webit)
        self._log(f"Show wells: read {len(wl)} wells from {path} "
                  f"(esize={esize})")
        QMessageBox.information(
            self, "Wells",
            f"{len(wl)} well position(s) read from {path}.\n"
            f"{flagged} already flagged (bit WELL).\n"
            "The wells are highlighted; use 'Make wells' to place them.")

    def save_connect_lst(self):
        """Write nodal connection data to CONNECT.LST
        (nd.f90 save_conns)."""
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save connection info", DEMO_DIR,
            "Connection list (CONNECT.LST);;All files (*)")
        if not path:
            return
        try:
            connections.write_connect_lst(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Save connections", str(exc))
            return
        self._log(f"Wrote connection info to {path}")

    def pressure_head(self):
        """Convert head to pressure head: nprop = nprop - y
        (nd.f90 press_head)."""
        if not self._require_grid():
            return
        if not self.grid.nprop:
            QMessageBox.information(
                self, "Pressure head", "No nprop values (load nprop first).")
            return
        editing.pressure_head_from_nprop(self.grid)
        self._refresh_grid("Converted head to pressure head "
                           "(nprop = nprop - y)")

    def make_bnd_segs(self):
        """Form ordered sets of boundary segments for each area
        (segs.f90 make_bnd_segs)."""
        if not self._require_grid():
            return
        try:
            editing.make_bnd_segs(self.grid)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Make boundary segments",
                                 str(exc))
            return
        n = sum(len(b) for b in self.grid.bs) if self.grid.bs else 0
        self._log(f"Made boundary segment lists for {self.grid.area} "
                  f"area(s): {n} segment(s) total")
        self.view.mark_dirty(); self.view.update()

    def fix_short_segs(self):
        """Batch removal of short boundary segments
        (gen2.f90 fix_short_segs_batch)."""
        if not self._require_grid():
            return
        segl, ok = QInputDialog.getDouble(
            self, "Fix short segments",
            "Minimum segment length (units):", 1.0, 1e-9, 1e12, 9)
        if not ok:
            return
        try:
            n = checks.fix_short_segs_batch(self.grid, segl)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Fix short segments", str(exc))
            return
        self.view.clear_selection()
        self._refresh_grid(f"Fixed short segments: removed {n} "
                           f"segment(s) (boundary nodes now "
                           f"{self.grid.nn})")

    def make_hole(self):
        """Make / remove a hole by toggling the area containing the
        clicked point (gen.f90 make_hole)."""
        if not self._require_grid():
            return
        x, ok = QInputDialog.getDouble(self, "Toggle hole", "X:")
        if not ok:
            return
        y, ok = QInputDialog.getDouble(self, "Toggle hole", "Y:")
        if not ok:
            return
        try:
            a = editing.toggle_hole(self.grid, x, y)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Toggle hole", str(exc))
            return
        if a:
            self.area_panel.set_grid(self.grid)
            self._refresh_grid(f"Toggled hole flag on area {a}")
        else:
            self._log("No area found at that point")

    def _require_field(self):
        if self._field_data is None:
            QMessageBox.information(self, "Field data", "Load field data first (File > Data files).")
            return False
        return True

    def krige_nodes(self):
        if not self._require_grid() or not self._require_field():
            return
        ch = self._chosen_nodes()
        krige.krige_nodes(self.grid, self._field_data,
                          [c + 1 for c in ch] or None)
        self._refresh_grid("Kriged field data to nodes (nprop)")

    def krige_elements(self):
        if not self._require_grid() or not self._require_field():
            return
        ch = self._chosen_elems()
        krige.krige_elements(self.grid, self._field_data,
                             [e + 1 for e in ch] or None)
        self._refresh_grid("Kriged field data to elements (eprop)")

    def fit_variogram(self):
        if not self._require_field():
            return
        try:
            vg = krige.fit_semivariogram(self._field_data)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Variogram", str(exc))
            return
        self._field_data.variogram = vg
        self._log(f"Fitted {vg.model} variogram: sigma2={vg.sigma2:.4g} "
                  f"range={vg.range:.4g} slope={vg.slope:.4g}")

    def _require_raster(self):
        if self._raster is None:
            QMessageBox.information(self, "Raster", "Load a raster first (File > Data files).")
            return False
        return True

    def raster_to_nprop(self):
        if not self._require_grid() or not self._require_raster():
            return
        ch = self._chosen_nodes()
        raster.raster_to_nprop(self._raster, self.grid,
                               [c + 1 for c in ch] or None)
        self._refresh_grid("Interpolated raster to nodes (nprop)")

    def raster_to_eprop(self):
        if not self._require_grid() or not self._require_raster():
            return
        ch = self._chosen_elems()
        raster.raster_to_eprop(self._raster, self.grid,
                               [e + 1 for e in ch] or None)
        self._refresh_grid("Interpolated raster to elements (eprop)")

    def krige_raster(self):
        if not self._require_raster() or not self._require_field():
            return
        try:
            out = raster.raster_from_field_data(self._field_data, self._raster)
            self._raster = out
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Krige raster", str(exc))
            return
        self._log("Kriged raster from field data")

    def relax_raster(self):
        if not self._require_raster():
            return
        self._raster = raster.relax_raster(self._raster)
        self._log("Relaxed raster")

    def trim_raster(self):
        if not self._require_grid() or not self._require_raster():
            return
        try:
            self._raster = raster.trim_raster(
                self._raster, self.grid.xmin, self.grid.xmax,
                self.grid.ymin, self.grid.ymax)
        except ValueError as exc:
            QMessageBox.critical(self, "Trim raster", str(exc))
            return
        self._log("Trimmed raster to grid bounds")

    def read_wells(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Read well file", DEMO_DIR, "Well files (*.wel)")
        if not path:
            return
        try:
            self._well_esize, self._wells = wells.read_wells(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Read wells", str(exc))
            return
        self._log(f"Read {len(self._wells)} wells from {path} "
                  f"(esize={self._well_esize})")

    def make_wells(self):
        if not self._require_grid():
            return
        wl = getattr(self, "_wells", None)
        if not wl:
            QMessageBox.information(self, "Wells", "Read a well file first.")
            return
        n = wells.make_wells(self.grid, wl)
        self._refresh_grid(f"Placed {n} wells")

    def refine_wells(self):
        if not self._require_grid():
            return
        wl = getattr(self, "_wells", None)
        if not wl:
            QMessageBox.information(self, "Wells", "Read a well file first.")
            return
        esize = getattr(self, "_well_esize", 0.0)
        wells.refine_wells(self.grid, wl, esize)
        self._refresh_grid(f"Refined around wells -> {self.grid.ne} elements")

    def save_bc(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save bc", DEMO_DIR, "bc file (*.bc *.*)")
        if not path:
            return
        try:
            bc.save_bc(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Save bc", str(exc))
            return
        self._log(f"Saved bc to {path}")

    def load_bc(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Load bc", DEMO_DIR, "bc file (*.bc *.*)")
        if not path:
            return
        try:
            name = bc.load_bc(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Load bc", str(exc))
            return
        self._refresh_grid(f"Loaded bc '{name}'")

    def save_bc_ascii(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save bc ascii", DEMO_DIR, "bc file (*.bc *.*)")
        if not path:
            return
        try:
            bc.save_bc_ascii(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Save bc", str(exc))
            return
        self._log(f"Saved bc ascii to {path}")

    def load_bc_ascii(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Load bc ascii", DEMO_DIR, "bc file (*.bc *.*)")
        if not path:
            return
        try:
            name = bc.load_bc_ascii(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Load bc", str(exc))
            return
        self._refresh_grid(f"Loaded bc ascii '{name}'")

    def export_bc(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Export bc (HGS)", DEMO_DIR, "bc export (*.*)")
        if not path:
            return
        try:
            bc.export_bc(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Export bc", str(exc))
            return
        self._log(f"Exported bc to {path}")

    def load_export_bc(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Load exported bc", DEMO_DIR, "bc export (*.*)")
        if not path:
            return
        try:
            name = bc.load_export_bc(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Load bc", str(exc))
            return
        self._refresh_grid(f"Loaded exported bc '{name}'")

    def sfunc(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Write stream-function file", DEMO_DIR, "sf file (*.*)")
        if not path:
            return
        try:
            bc.sfunc(self.grid, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "sfunc", str(exc))
            return
        self._log(f"Wrote stream-function file {path}")

    def ltg3(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Write ltg3 file", DEMO_DIR, "ltg3 file (*.*)")
        if not path:
            return
        try:
            out = getattr(self, "_velocity", None)
            bc.ltg3(self.grid, path, velocity=out)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "ltg3", str(exc))
            return
        self._log(f"Wrote ltg3 file {path}")

    def flux_leaving(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Write flux-leaving file", DEMO_DIR, "flux file (*.*)")
        if not path:
            return
        try:
            out = getattr(self, "_velocity", None)
            total = bc.flux_leaving(self.grid, path, velocity=out)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Flux", str(exc))
            return
        self._log(f"Wrote flux-leaving file {path} (total flux {total:.4g})")

    # ------------------------------------------------------------------
    # velocity / vector slots
    # ------------------------------------------------------------------
    def read_mprops(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Read material properties (.mprops)", DEMO_DIR,
            "mprops file (*.mprops *.*)")
        if not path:
            return
        try:
            self._mprops = vector.read_mprops(path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Read mprops", str(exc))
            return
        mats = self._mprops.materials
        self._log(f"Read mprops {path}: {len(mats)} material(s)")
        for m in mats:
            kx, ky = self._mprops.conductivity(m)
            self._log(f"  mat {m}: K=({kx:.4g},"
                      f"{ky:.4g}) por={self._mprops.porosity(m):.4g}")

    def calc_velocity(self):
        if not self._require_grid():
            return
        nodes = self._chosen_nodes()
        head_at = None
        darcy = True
        if nodes:
            sel = set(n + 1 for n in nodes)
            head_at = lambda n: float(self.grid.nprop[n - 1]) \
                if n in sel else 0.0
        ok, value = QInputDialog.getDouble(
            self, "Velocity", "Darcy velocity (default 1e-6 m/s):",
            1.0e-6, 0.0, 1.0, 10)
        if ok:
            try:
                self._velocity = vector.calc_velocity(
                    self.grid, self._mprops, darcy=darcy, head_at=head_at,
                    k_default=value)
            except Exception as exc:            # noqa: BLE001
                QMessageBox.critical(self, "Velocity", str(exc))
                return
        else:
            return
        mags = [math.hypot(vx, vy) for vx, vy in self._velocity]
        self._log(f"Calculated {len(self._velocity)} element velocities "
                  f"(max |v| {max(mags):.4g})")
        if self._velocity and self._velocity[0][0] == 0.0:
            self._log("  note: all velocities zero (flat heads / no flow)")

    def save_evec_ascii(self):
        if self._velocity is None:
            QMessageBox.information(
                self, "evec", "Calculate velocities first (Edit > Velocity).")
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save evec ascii", DEMO_DIR, "evec file (*.evec *.*)")
        if not path:
            return
        try:
            vector.save_evec_ascii(path, self._velocity)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "evec", str(exc))
            return
        self._log(f"Wrote evec ascii to {path}")

    def save_velocity_fld(self):
        if not self._require_grid():
            return
        if self._velocity is None:
            QMessageBox.information(
                self, "fld", "Calculate velocities first (Edit > Velocity).")
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save velocity to HGS .fld", DEMO_DIR, "field file (*.fld)")
        if not path:
            return
        try:
            vector.vectors_to_fld(self.grid, self._velocity, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "fld", str(exc))
            return
        self._log(f"Wrote velocity field files {path} (+ _vx.fld, _vy.fld)")

    def export_vtk_file(self):
        self._export_vtk_common(use_velocity=False)

    def export_vtk(self):
        self._export_vtk_common(use_velocity=True)

    def _export_vtk_common(self, use_velocity=False):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Export VTK / mesh", DEMO_DIR, "VTK (*.vtk);;VTU (*.vtu)")
        if not path:
            return
        ev = self._velocity if (use_velocity and self._velocity) else None
        try:
            meshio_io.write_mesh(self.grid, path, ev=ev)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "VTK export", str(exc))
            return
        self._log(f"Exported mesh to {path}"
                  + (" (with velocity vectors)" if ev is not None else ""))

    def export_quiver_png(self):
        if not self._require_grid():
            return
        if self._velocity is None:
            QMessageBox.information(
                self, "Quiver", "Calculate velocities first (Edit > Velocity).")
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Export velocity quiver PNG", DEMO_DIR,
            "PNG image (*.png)")
        if not path:
            return
        try:
            ok = vector.write_quiver_png(self.grid, self._velocity, path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Quiver", str(exc))
            return
        if ok:
            self._log(f"Wrote quiver plot to {path}")
        else:
            self._log("matplotlib not available - skipped quiver export")

    # ------------------------------------------------------------------
    # basin slots
    # ------------------------------------------------------------------
    def delineate_basins(self):
        if not self._require_grid():
            return
        nodes = self._chosen_nodes()
        chosen = [n + 1 for n in nodes] or None
        try:
            seeds, self._basin_num, self._basin_exits = \
                basin.delineate_basins(self.grid, chosen)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Basins", str(exc))
            return
        self._log(f"Delineated {len(self._basin_exits)} basin(s) "
                  f"from {len(seeds)} seed(s)")
        # highlight the chosen outlet nodes on the view
        if chosen:
            self.view.set_selected_nodes([c - 1 for c in chosen])
        self._log("  Exit elevations:")
        for b, (elev, dr, dnode) in sorted(self._basin_exits.items()):
            self._log(f"    basin {b}: exit {elev:.4g} "
                      f"drains->{dr} at node {dnode}")

    def basin_summary(self):
        if self._basin_num is None:
            QMessageBox.information(
                self, "Basins", "Run Edit > Basins > Delineate basins first.")
            return
        stats = basin.basin_summary(self.grid, self._basin_num)
        self._log("Basin summary:")
        for b, s in sorted(stats.items()):
            self._log(f"  basin {b}: {s['nn']} nodes, "
                      f"nprop min {s['min']:.4g} max {s['max']:.4g} "
                      f"mean {s['mean']:.4g}")

    def basin_exit_log(self):
        if self._basin_exits is None:
            QMessageBox.information(
                self, "Basins", "Run Edit > Basins > Delineate basins first.")
            return
        for b, (elev, dr, dnode) in sorted(self._basin_exits.items()):
            self._log(f"Basin {b}: exit {elev:.4g} drains->{dr} node {dnode}")

    def nprop_from_basin_exit(self):
        if not self._require_grid():
            return
        if self._basin_exits is None or self._basin_num is None:
            QMessageBox.information(
                self, "Basins", "Run Edit > Basins > Delineate basins first.")
            return
        try:
            basin.nprop_from_basin_exit_elev(
                self.grid, self._basin_num,
                {b: e[0] for b, e in self._basin_exits.items()})
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Basins", str(exc))
            return
        self._refresh_grid("Raised nprop to basin exit elevations")

    def remove_plateaus(self):
        if not self._require_grid():
            return
        nodes = self._chosen_nodes()
        chosen = [n + 1 for n in nodes] or None
        try:
            n = basin.remove_plateaus(self.grid, chosen)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Remove plateaus", str(exc))
            return
        self._refresh_grid(f"Adjusted nprop at {n} plateau node(s)")

    # ------------------------------------------------------------------
    # river slots
    # ------------------------------------------------------------------
    def read_reach(self):
        path, _ = QFileDialog.getOpenFileName(
            self, "Read reach file", DEMO_DIR, "reach file (*.reach* *.*)")
        if not path:
            return
        try:
            self._reach = river.read_reach(path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Reach", str(exc))
            return
        name, rows = self._reach
        self._log(f"Read reach {path}: name '{name}', {len(rows)} nodes")
        self._log("  first 10: " + " ".join(
            f"{n}" for n, _ in rows[:10]))

    def save_reach(self):
        if getattr(self, "_reach", None) is None:
            QMessageBox.information(
                self, "Reach", "Read a reach file first (Edit > River).")
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save reach file", DEMO_DIR, "reach file (*.reach* *.*)")
        if not path:
            return
        try:
            name, rows = self._reach
            river.save_reach(path, name, rows)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Reach", str(exc))
            return
        self._log(f"Saved reach to {path}")

    def read_hec2(self):
        path, _ = QFileDialog.getOpenFileName(
            self, "Read HEC2 cross sections", DEMO_DIR, "HEC2 (*.HEC2 *.*)")
        if not path:
            return
        try:
            secs = river.read_hec2_data(path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "HEC2", str(exc))
            return
        self._secs = secs
        self._log(f"Read {len(secs)} HEC2 cross-section(s) from {path}")
        for s in secs[:10]:
            self._log(f"  sec {s.secno}: {s.nstations} stations, "
                      f"thalweg {s.thalweg()[1]:.4g}")
        if len(secs) > 10:
            self._log(f"  ... and {len(secs) - 10} more")

    def hec2_project(self):
        """Project the read HEC2 sections onto the digitised reach
        (rivers.f90 ``hec2_to_reach``)."""
        secs = getattr(self, "_secs", None)
        if not secs:
            QMessageBox.information(
                self, "HEC2", "Read a HEC2 file first (Edit > River).")
            return
        if not self._require_grid():
            return
        reach = self._chosen_nodes()
        if len(reach) < 2:
            QMessageBox.information(
                self, "HEC2", "Chose the reach boundary nodes first "
                "(outlet-first polyline of 2+ nodes).")
            return
        try:
            out = river.hec2_to_reach(secs, reach)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "HEC2", str(exc))
            return
        self._hec2_xsg = out
        self._log(f"Projected {len(out)} HEC2 section(s) onto the reach")
        for i, ((xl, yl), (xc, yc), (xr, yr)) in enumerate(out):
            self._log(f"  sec {secs[i].secno}: "
                      f"L({xl:.4g},{yl:.4g}) C({xc:.4g},{yc:.4g}) "
                      f"R({xr:.4g},{yr:.4g})")

    def hec2_elev(self):
        """Assign node property nprop from HEC2 bed elevations
        (rivers.f90 ``hec2_elevations``)."""
        secs = getattr(self, "_secs", None)
        xsg = getattr(self, "_hec2_xsg", None)
        if not secs or not xsg:
            QMessageBox.information(
                self, "HEC2",
                "Read a HEC2 file and project it onto the reach first "
                "(Edit > River).")
            return
        if not self._require_grid():
            return
        reach = self._chosen_nodes()
        if len(reach) < 2:
            QMessageBox.information(
                self, "HEC2", "Chose the reach boundary nodes first.")
            return
        try:
            river.hec2_elevations(self._grid, secs, xsg, reach)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "HEC2", str(exc))
            return
        self._log("Assigned HEC2 bed elevations to nprop for "
                  f"{self._grid.nn} nodes")
        self._on_props_changed()

    def chain_reach(self):
        if not self._require_grid():
            return
        # Build segments from the selected element edges along the
        # chosen boundary (simplified): ask the user for a sequence of
        # node pairs, or use the selected nodes as chain.
        nodes = self._chosen_nodes()
        if len(nodes) < 2:
            QMessageBox.information(
                self, "Reach", "Select at least 2 chain nodes first.")
            return
        try:
            chain = river.cseg_2_reach(
                [(nodes[i] + 1, nodes[i + 1] + 1)
                 for i in range(len(nodes) - 1)])
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Reach", str(exc))
            return
        self._reach = ("reach", [(n, 0.0) for n in chain])
        self._log(f"Built reach chain of {len(chain)} nodes")

    def calc_grad_vec(self):
        """Calculate per-element gradient vectors from nprop into
        ``self._velocity`` (rivers.f90 ``calc_gradient_vector``)."""
        if not self._require_grid():
            return
        if not self.grid.nprop:
            QMessageBox.information(
                self, "Gradient", "Assign nprop first (Edit > Node).")
            return
        try:
            out = river.calc_gradient_vector(self.grid)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Gradient", str(exc))
            return
        self._velocity = out
        mags = [math.hypot(vx, vy) for vx, vy in out]
        self._log(f"Calculated {len(out)} element gradient vectors "
                  f"(max |g| {max(mags):.4g}); stored for ltg3 / "
                  "flux-leaving")

    def add_hydrograph(self):
        """Add a hydrograph from the chosen nodes (ordered upstream ->
        downstream). Mirrors hydrograph.f90 add_hydrograph."""
        if not self._require_grid():
            return
        nodes = self._chosen_nodes()
        if len(nodes) < 2:
            QMessageBox.information(
                self, "Hydrograph",
                "Select at least 2 chain nodes first (right-click).")
            return
        name, ok = QInputDialog.getText(
            self, "Add hydrograph", "Hydrograph name:", text="hydrograph")
        if not ok:
            return
        name = name.strip() or "hydrograph"
        try:
            hyd = hyd_mod.add_hydrograph(
                self.grid, [n + 1 for n in nodes], name=name)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Hydrograph", str(exc))
            return
        if self._hydrographs is None:
            self._hydrographs = []
        self._hydrographs.append(hyd)
        ncontrib = sum(len(c) for c in hyd.contributing)
        self._log(f"Added hydrograph '{name}': {len(hyd.nodes)} chain "
                  f"nodes, {ncontrib} contributing nodes")
        # highlight the chain on the view
        try:
            self.view.set_selected_nodes([n - 1 for n in hyd.nodes])
        except Exception:            # noqa: BLE001
            pass
        self.view.update()

    def save_hydrograph(self):
        """Save all hydrographs (hydrograph.f90 save_hydrograph)."""
        if not self._require_grid():
            return
        if not self._hydrographs:
            QMessageBox.information(
                self, "Save hydrograph",
                "No hydrographs defined yet. Use 'Add hydrograph from "
                "chosen nodes' first.")
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Save hydrograph",
            os.path.join(DEMO_DIR, "hydrograph"),
            "hydrograph (*.hydrograph.* *.*)")
        if not path:
            return
        try:
            out = hyd_mod.save_hydrograph(
                self.grid, os.path.splitext(path)[0], self._hydrographs)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Save hydrograph", str(exc))
            return
        self._log(f"Saved {len(self._hydrographs)} hydrograph(s) to {out}")

    def read_hydrograph(self):
        """Read hydrographs from a file (hydrograph.f90 read_hydrograph)."""
        if not self._require_grid():
            return
        path, _ = QFileDialog.getOpenFileName(
            self, "Read hydrograph", DEMO_DIR,
            "hydrograph (*.hydrograph.* *.*)")
        if not path:
            return
        try:
            hysts = hyd_mod.read_hydrograph(path)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Read hydrograph", str(exc))
            return
        self._hydrographs = hysts
        for hyd in self._hydrographs:
            ncontrib = sum(len(c) for c in hyd.contributing)
            self._log(f"Read hydrograph '{hyd.name}': {len(hyd.nodes)} "
                      f"chain nodes, {ncontrib} contributing nodes")
        self._log(f"Read {len(self._hydrographs)} hydrograph(s) from {path}")

    # ------------------------------------------------------------------
    # quality slots
    # ------------------------------------------------------------------
    def quality_analysis(self):
        if not self._require_grid():
            return
        try:
            stats = quality.quality_stats(self.grid)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Quality", str(exc))
            return
        self._log("Mesh quality:")
        self._log(f"  n elements : {stats['ne']}")
        self._log(f"  min angle  : {stats['min_angle']:.4g} deg")
        self._log(f"  max angle  : {stats['max_angle']:.4g} deg")
        self._log(f"  aspect     : {stats['aspect_ratio_95']:.4g} (95th pct)")
        self._log(f"  skew       : {stats['mean_skew']:.4g} (mean)")
        self._log(f"  area range : {stats['min_area']:.4g} .. "
                  f"{stats['max_area']:.4g}")

    def write_quality_report(self):
        if not self._require_grid():
            return
        path, _ = QFileDialog.getSaveFileName(
            self, "Write quality report", DEMO_DIR, "text file (*.txt)")
        if not path:
            return
        try:
            stats = quality.quality_stats(self.grid)
            with open(path, "w") as f:
                for k, v in sorted(stats.items()):
                    f.write(f"{k}: {v}\n")
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Quality", str(exc))
            return
        self._log(f"Wrote quality report to {path}")

    # ------------------------------------------------------------------
    # check menu slots
    # ------------------------------------------------------------------
    def check_zero_area(self):
        if not self._require_grid():
            return
        els = checks.zero_area_elements(self.grid)
        self._log(f"Zero-area elements: {len(els)}")
        if els:
            self.view.set_selected_elements([e - 1 for e in els[:1000]])
            self._log("  " + " ".join(str(e) for e in els[:100]))

    def check_closest(self):
        if not self._require_grid():
            return
        pairs = checks.closest_node_pairs(self.grid)[:20]
        self._log("Closest node pairs (not sharing an edge):")
        for n1, n2, d in pairs:
            self._log(f"  ({n1},{n2}) {d:.4g}")

    def write_chk(self):
        if not self._require_grid():
            return
        prefix, _ = QFileDialog.getSaveFileName(
            self, "Write .chk file", DEMO_DIR, "prefix (*)")
        if not prefix:
            return
        try:
            els = checks.write_zero_area_list(self.grid, prefix)
        except Exception as exc:            # noqa: BLE001
            QMessageBox.critical(self, "Write .chk", str(exc))
            return
        self._log(f"Wrote {prefix}.chk ({len(els)} zero-area elements)")

    # ==================================================================
    # generation (background thread)
    # ==================================================================
    def generate_mesh(self):
        if not self.grid or self.grid.area == 0:
            QMessageBox.information(
                self, "Generate", "Load a boundary (.dig/.gen) first.")
            return
        if self._thread is not None:
            return

        engine = self.engine_combo.currentText()
        self.progress.setVisible(True)
        self.progress.setRange(0, 100)
        self.progress.setValue(0)
        self.status.showMessage("Generating mesh...")

        # gmsh's python module works only on the main thread, so run it
        # synchronously with a modal dialog that pumps events.
        if engine == "gmsh":
            self._generate_main_thread(engine)
            return

        self._thread = QThread(self)
        self._worker = _GenerateWorker(self.grid, engine)
        self._worker.moveToThread(self._thread)
        self._thread.started.connect(self._worker.run)
        self._worker.progress.connect(self._on_gen_progress)
        self._worker.finished_ok.connect(self._on_gen_done)
        self._worker.failed.connect(self._on_gen_failed)
        self._thread.finished.connect(self._thread.deleteLater)
        self._thread.finished.connect(self._cleanup_thread)
        self._thread.start()

    def _generate_main_thread(self, engine):
        """Run generator.generate() on the main thread (for gmsh)."""
        from PyQt5.QtWidgets import QProgressDialog
        dlg = QProgressDialog("Generating mesh (gmsh)...",
                              None, 0, 100, self)
        dlg.setWindowTitle("Mesh generation")
        dlg.setWindowModality(Qt.WindowModal)
        dlg.setMinimumDuration(0)
        dlg.setValue(0)

        def progress(pct, msg):
            dlg.setValue(int(pct))
            if msg:
                dlg.setLabelText(msg)
                self.status.showMessage(msg)

        try:
            out = generator.generate(self.grid, progress=progress,
                                     engine=engine)
            dlg.close()
            self._on_gen_done(out)
            self._finish_gen()
        except Exception as exc:            # noqa: BLE001
            dlg.close()
            self._on_gen_failed(str(exc))
        finally:
            self.progress.setVisible(False)

    def _on_gen_progress(self, pct, msg):
        self.progress.setValue(int(pct))
        self.status.showMessage(msg)

    def _on_gen_done(self, grid):
        self._set_grid(grid)
        self._finish_gen()
        self.status.showMessage(
            f"Done: {grid.nn} nodes, {grid.ne} elements", 8000)
        self._log(f"Generation finished: {grid.nn} nodes, "
                  f"{grid.ne} elements")

    def _on_gen_failed(self, msg):
        self._finish_gen()
        self.status.showMessage("Generation failed", 8000)
        self._log("Generation failed: " + msg)
        QMessageBox.critical(self, "Generation error", msg)

    def _finish_gen(self):
        self.progress.setVisible(False)
        if self._thread is not None:
            self._thread.quit()
            self._thread = None
            self._worker = None

    def _cleanup_thread(self):
        self._thread = None
        self._worker = None

    # ==================================================================
    def _log(self, text):
        self.log.appendPlainText(text)

    def closeEvent(self, e):
        if self._thread is not None and self._thread.isRunning():
            self._thread.quit()
            self._thread.wait(2000)
        super().closeEvent(e)
