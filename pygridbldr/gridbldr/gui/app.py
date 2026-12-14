"""Application entry point for the pygridbldr GUI."""

from __future__ import annotations

import argparse
import os
import sys

from PyQt5.QtWidgets import QApplication

from ..core.grid import Grid
from ..core import iofmt

from .mainwindow import MainWindow

DEMO_DIR = os.path.join(os.path.dirname(__file__), "..", "..", "..", "demo")


def _load_initial(path):
    """Load a mesh file into a Grid, or return an empty Grid."""
    if not path:
        return Grid()
    ext = os.path.splitext(path)[1].lower()
    try:
        if ext == ".dig":
            return iofmt.read_dig(path)
        if ext == ".gen":
            return iofmt.read_gendat(path)
        if ext == ".2dm":
            return iofmt.read_2dm(path)
        if ext == ".grd":
            return iofmt.read_grid_binary(path[:-4])
        # unknown extension -- try .dig
        return iofmt.read_dig(path)
    except Exception as exc:            # noqa: BLE001
        print(f"error loading {path}: {exc}", file=sys.stderr)
        return Grid()


def run(grid=None, argv=None):
    """Start the GUI.  ``grid`` may be a :class:`Grid` to display.

    Returns the integer exit status.
    """
    app = QApplication.instance() or QApplication(argv or sys.argv)
    win = MainWindow(grid or Grid())
    win.show()
    return app.exec_()


def main():
    parser = argparse.ArgumentParser(
        description="pygridbldr - interactive 2D mesh GUI "
                    "(OpenGL when available, software rendering "
                    "otherwise)")
    parser.add_argument("file", nargs="?",
                        help="optional mesh file (.dig, .gen, .2dm, .grd)")
    args = parser.parse_args()

    grid = _load_initial(args.file)
    if grid.nn:
        print(f"loaded {grid.nn} nodes, {grid.ne} elements")
    sys.exit(run(grid, sys.argv))


if __name__ == "__main__":
    main()
