# Installation

## Requirements

- Python **3.8+**
- [NumPy](https://numpy.org) (optional, used by a few helpers)

Optional components:

| Component | Needed for | Install |
|---|---|---|
| PyQt5 | the desktop GUI | `pip install PyQt5` |
| `gmsh` python module | the gmsh engine (default) | `pip install gmsh` |
| `triangle` executable | the triangle engine | system package (`triangle`) |
| shapely | robust region-point placement | `pip install shapely` |
| meshio | VTK/VTU/XDMF & other mesh export | `pip install meshio` |
| matplotlib | velocity quiver plots | `pip install matplotlib` |

## From the source tree

pygridbldr is pure Python and can be used straight from the checkout.
No build step is required:

```bash
cd pygridbldr
python -c "from gridbldr.core.generator import generate; print('ok')"
```

Because the repository uses a **src-less layout** (`gridbldr/` is at the
top level), running from the `pygridbldr/` directory puts the package on
`sys.path` automatically.

## Via pip

The project ships a `pyproject.toml` and builds a clean wheel:

```bash
pip install .[all]           # everything (GUI, gmsh, shapely, meshio, matplotlib, tests)
pip install .[gui]           # GUI only
pip install .[analysis]      # + velocity quiver / VTK-mesh export
pip install .                # core only (advancing_front engine)
```

On Debian/Ubuntu with PEP 668 (externally managed environment) you need
a virtual environment or `--break-system-packages`:

```bash
python3 -m venv .venv
.venv/bin/pip install .[all]
```

## Console scripts

Installing registers two entry points:

- `pygridbldr` — opens the GUI
- `pygridbldr-core` — alias of the same

which are equivalent to `python -m gridbldr.gui.app`.

## Quick check

```bash
python -m pytest tests/       # run the test suite (120 tests)
```
