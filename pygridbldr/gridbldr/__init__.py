"""
pygridbldr - a Python port of GRID BUILDER
===========================================

GRID BUILDER is a finite-element mesh generator written by R.G. McLaren
(University of Waterloo) that produces 2-D (plan-view or cross-section)
triangular/quadrilateral meshes for the HydroGeoSphere (HGS) modelling
program.

This package is a clean-room Python re-implementation of the core mesh
generation algorithms (boundary-node insertion + advancing-front style
triangulation) and the file formats used by the original Fortran code.

Components
----------
gridbldr.core     : library (mesh data model + mesh generation + I/O)
gridbldr.cli      : command-line interface
gridbldr.gui      : desktop GUI (PyQt5 + OpenGL view)

Start the GUI with::

    python -m gridbldr.gui.app [meshfile]
    # or
    python -c "from gridbldr.gui import main; main()"
"""

from .core.grid import Grid, AreaProperties
from .core import geometry, iofmt

__version__ = "1.0.0"
__all__ = ["Grid", "AreaProperties", "geometry", "iofmt", "__version__"]
