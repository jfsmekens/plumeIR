"""
The package's layers: a Python package first, a command line second, a GUI
third (decided 2026-12-09; ``docs/ARCHITECTURE.md`` section 7).

Every module belongs to one layer, and imports only from its own layer and
those before it::

    core → series → plotting → layouts → cli → gui

``core`` and ``series`` compute every number plumeIR reports, so they import
no matplotlib; nothing outside ``gui`` imports tkinter.  Imports are read from
the source (every ``import`` statement, at module level or inside a function),
so an import placed inside a function to dodge the rule still counts.

The code did not follow the rule when it was written down.  Its departures are
listed below as known; each step of the refactor removes its entries, and a
test fails on a departure that is not listed *and* on a listed one that is
gone, so the lists only shrink, and only on purpose.  They must be empty
before v3.0.

Modules are classified by the layer they are moving to, not where they sit
today: ``path_tracer.py`` is series.

This checks the direction of imports only.  It does not see a plot function
that draws only from a layout's state through an object passed in
(as ``plotting/panels.py`` did until step 4g), or a command line that holds a step of its own
without importing upward; the plot-contract tests (step 4) and
``test/test_series.py`` (the run as a library call) cover those.
"""

from __future__ import annotations

import ast
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
PACKAGE = ROOT / "plumeIR"

LAYERS = ("core", "series", "plotting", "layouts", "cli", "gui")

#: Modules outside core, by path relative to ``plumeIR/``.  A path ending in
#: ``/`` takes every module below it.
LAYER_OF = {
    "series": ("path_tracer.py", "series/", "analysis/__init__.py",
               "analysis/change.py", "analysis/components.py", "analysis/data.py", "analysis/mlpca.py",
               "analysis/ratios.py", "analysis/report.py", "analysis/windows.py",
               "analysis/xgas.py"),
    "plotting": ("plotting/",),
    "layouts": ("layouts/",),
    "cli": ("cli/", "__main__.py"),
    "gui": ("gui/",),
}

#: Third-party packages a layer may not import: matplotlib below plotting
#: (cmcrameri imports pyplot), tkinter below the GUI.
FORBIDDEN = {
    "core": ("matplotlib", "cmcrameri", "tkinter"),
    "series": ("matplotlib", "cmcrameri", "tkinter"),
    "plotting": ("tkinter",),
    "layouts": ("tkinter",),
    "cli": ("tkinter",),
    "gui": (),
}

#: Departures as found on 2026-12-09 (``main`` at 4348a87): (module, what it
#: imports).  Remove an entry with the change that ends it.
KNOWN_UPWARD: set = set()

KNOWN_FORBIDDEN: set = set()

#: Modules whose import must not load matplotlib, in a fresh interpreter:
#: what a parallel worker and a headless script import.
HEADLESS = ("plumeIR", "plumeIR.series.prepare", "plumeIR.retrieval.run",
            "plumeIR.series.folder", "plumeIR.series.run", "plumeIR.series.results",
            "plumeIR.analysis")
KNOWN_HEADLESS: set = set()


# =============================================================================
# Reading the imports
# =============================================================================

def _modules() -> dict[str, Path]:
    """Every module, keyed by its path relative to ``plumeIR/``."""
    return {p.relative_to(PACKAGE).as_posix(): p for p in sorted(PACKAGE.rglob("*.py"))
            if "__pycache__" not in p.parts}


def layer_of(module: str) -> str:
    """The layer of a module path (relative to ``plumeIR/``): a module named
    exactly wins over a folder, a deeper folder over a shallower one."""
    best, best_len = "core", -1
    for layer, patterns in LAYER_OF.items():
        for pat in patterns:
            if module == pat:
                return layer
            if pat.endswith("/") and module.startswith(pat) and len(pat) > best_len:
                best, best_len = layer, len(pat)
    return best


def _resolve(dotted: str, modules: dict[str, Path]) -> str | None:
    """The module path a ``plumeIR.x.y`` name refers to, or ``None``."""
    parts = dotted.split(".")[1:]
    while parts:
        stem = "/".join(parts)
        for candidate in (f"{stem}.py", f"{stem}/__init__.py"):
            if candidate in modules:
                return candidate
        parts.pop()
    return None


def _package(module: str) -> str:
    """Dotted package of a module path, for relative imports."""
    parts = ["plumeIR", *module.split("/")[:-1]]
    return ".".join(parts)


def imports(module: str, path: Path) -> tuple[set[str], set[str]]:
    """
    What a module imports.

    Returns
    -------
    internal : set of str
        plumeIR modules, as paths relative to ``plumeIR/``.
    external : set of str
        Top-level names of other packages.
    """
    modules = _modules()
    internal, external = set(), set()
    tree = ast.parse(path.read_text(encoding="utf-8"))
    for node in ast.walk(tree):
        names: list[str] = []
        if isinstance(node, ast.Import):
            names = [a.name for a in node.names]
        elif isinstance(node, ast.ImportFrom):
            base = node.module or ""
            if node.level:
                pkg = _package(module).split(".")
                pkg = pkg[:len(pkg) - node.level + 1]
                base = ".".join([*pkg, base] if base else pkg)
            # ``from plumeIR.x import y`` may name a module y.
            names = [base] + [f"{base}.{a.name}" for a in node.names]
        for name in names:
            if name == "plumeIR" or name.startswith("plumeIR."):
                target = _resolve(name, modules)
                if target is not None and target != module:
                    internal.add(target)
            elif name:
                external.add(name.split(".")[0])
    # A package __init__ found through ``from plumeIR.x import y`` hides y.
    internal -= {m for m in internal if m.endswith("__init__.py")
                 and any(o.startswith(m[:-len("__init__.py")]) and o != m for o in internal)}
    return internal, external


def upward_imports() -> set[tuple[str, str]]:
    """``(module, imported)`` pairs where a module imports a later layer."""
    rank = {layer: i for i, layer in enumerate(LAYERS)}
    out = set()
    for module, path in _modules().items():
        internal, _ = imports(module, path)
        for target in internal:
            if rank[layer_of(target)] > rank[layer_of(module)]:
                out.add((module, target))
    return out


def forbidden_imports() -> set[tuple[str, str]]:
    """``(module, package)`` pairs where a layer imports a package it may not."""
    out = set()
    for module, path in _modules().items():
        _, external = imports(module, path)
        for pkg in FORBIDDEN[layer_of(module)]:
            if pkg in external:
                out.add((module, pkg))
    return out


def loads_matplotlib(name: str) -> bool:
    """Whether importing ``name`` in a fresh interpreter loads matplotlib."""
    code = f"import sys, {name}; print('matplotlib' in sys.modules)"
    out = subprocess.run([sys.executable, "-c", code], cwd=ROOT, capture_output=True,
                         text=True, check=True)
    return out.stdout.strip() == "True"


# =============================================================================
# Tests
# =============================================================================

def _compare(found: set, known: set, what: str) -> None:
    new = sorted(found - known)
    gone = sorted(known - found)
    assert not new, f"{what} not allowed by the layering rule: {new}"
    assert not gone, f"{what} listed as known but no longer present; remove them: {gone}"


def test_every_layer_is_known():
    for layer in LAYER_OF:
        assert layer in LAYERS
    assert set(FORBIDDEN) == set(LAYERS)


def test_imports_go_down_the_layers():
    _compare(upward_imports(), KNOWN_UPWARD, "Imports of a later layer")


def test_layers_import_only_their_packages():
    _compare(forbidden_imports(), KNOWN_FORBIDDEN, "Imports of a forbidden package")


def test_headless_imports_load_no_matplotlib():
    found = {name for name in HEADLESS if loads_matplotlib(name)}
    _compare(found, KNOWN_HEADLESS, "Modules whose import loads matplotlib")


def test_classification_reads_imports():
    """The reader finds a function-level import and an upward one."""
    internal, external = imports("series/prepare.py", PACKAGE / "series" / "prepare.py")
    assert "retrieval/run.py" in internal
    assert "logging" in external
    # A function-level import counts (``cli/analyse.py`` imports plotting
    # inside ``run_analysis``).
    internal, _ = imports("cli/analyse.py", PACKAGE / "cli" / "analyse.py")
    assert "plotting/figure_sets.py" in internal
    assert layer_of("layouts/canvas.py") == "layouts"
    assert layer_of("plotting/ratio.py") == "plotting"
    assert layer_of("config/builder.py") == "core"
