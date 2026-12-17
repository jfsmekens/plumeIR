"""
Checks of the example notebooks (``examples/notebooks/``) without running them.

They are executed, with their outputs saved, by the developer before a
release; these tests check what a reader of the repository sees: valid
notebooks, every one run top to bottom, no error and no machine path in the
outputs, and inline figures switched on where plumeIR's plots are used.
"""

from __future__ import annotations

import json
import re
from pathlib import Path

import pytest

NB_DIR = Path(__file__).resolve().parent.parent / "examples" / "notebooks"
NOTEBOOKS = sorted(NB_DIR.glob("*.ipynb"))

pytestmark = pytest.mark.skipif(not NOTEBOOKS, reason="no example notebooks in this tree")

# The character class in "User[s]" keeps this line from matching itself when
# the repository's files are swept for machine paths before publication.
MACHINE_PATH = re.compile(r"/User[s]/|/home/[a-z]|[A-Z]:\\\\Users|/private/|/tmp/")


def _book(path: Path) -> dict:
    return json.loads(path.read_text(encoding="utf-8"))


def _text(out: dict) -> str:
    parts = [out.get("text", "")]
    for mime, value in out.get("data", {}).items():
        if mime.startswith("text/"):
            parts.append(value)
    parts.extend(out.get("traceback", []))
    return "".join("".join(p) if isinstance(p, list) else p for p in parts)


@pytest.mark.parametrize("path", NOTEBOOKS, ids=lambda p: p.name)
def test_notebook_is_valid(path):
    nbformat = pytest.importorskip("nbformat")
    nbformat.validate(nbformat.read(path, as_version=4))


@pytest.mark.parametrize("path", NOTEBOOKS, ids=lambda p: p.name)
def test_notebook_was_run_in_order_without_errors(path):
    code = [c for c in _book(path)["cells"] if c["cell_type"] == "code"]
    counts = [c["execution_count"] for c in code]
    assert counts == list(range(1, len(code) + 1)), f"{path.name}: not run top to bottom"
    for i, cell in enumerate(code, start=1):
        for out in cell["outputs"]:
            assert out["output_type"] != "error", f"{path.name}, cell {i}: {out.get('ename')}"


@pytest.mark.parametrize("path", NOTEBOOKS, ids=lambda p: p.name)
def test_outputs_hold_no_machine_path(path):
    for cell in _book(path)["cells"]:
        for out in cell.get("outputs", []):
            hit = MACHINE_PATH.search(_text(out))
            assert hit is None, f"{path.name}: machine path {hit.group()!r} in an output"


@pytest.mark.parametrize("path", NOTEBOOKS, ids=lambda p: p.name)
def test_inline_figures_before_plumeIR_plots(path):
    """A pyplot-free figure is shown as text unless inline figures are on."""
    sources = ["".join(c["source"]) for c in _book(path)["cells"] if c["cell_type"] == "code"]
    uses = [i for i, s in enumerate(sources) if "plumeIR.plotting" in s or "plumeIR.layouts" in s]
    if uses:
        inline = [i for i, s in enumerate(sources) if "%matplotlib inline" in s]
        assert inline and inline[0] < uses[0], f"{path.name}: %matplotlib inline missing"
