"""
plumeIR v3 — Open Path FTIR spectral retrieval package.

The public interface, loaded on first use (``import plumeIR`` stays light and
imports no matplotlib)::

    import plumeIR

    res = plumeIR.run("layer.ini")              # a whole run; SeriesResults
    res = plumeIR.load_results(folder)          # a finished one, reopened
    session = plumeIR.start_run("layer.ini")    # the fits as they come
    cfg = plumeIR.build_config(raw_dict)        # a config without a file
    setup = plumeIR.prepare_run(cfg)            # references and parameters
    fits = plumeIR.fit_spectrum(spectrum, setup)

The command line (``plumeIR CONFIG``) is a client of these.

Logging
-------
The library only creates loggers (``logging.getLogger(__name__)``, all under
the ``'plumeIR'`` hierarchy) and attaches a ``NullHandler``.  It never adds a
console or file handler: the client does.  The command line attaches a console
handler and a log file in the run's output directory; a GUI attaches its own.
A script that wants to see progress can call, for example::

    logging.basicConfig(level=logging.INFO)
"""

from __future__ import annotations

import logging

__version__ = "3.0.0rc9"
__author__ = "J.-F. Smekens"

logging.getLogger("plumeIR").addHandler(logging.NullHandler())

#: Public name → module that defines it (loaded by ``__getattr__``).
_PUBLIC = {
    "run": "plumeIR.series.run",
    "start_run": "plumeIR.series.run",
    "load_results": "plumeIR.series.results",
    "SeriesResults": "plumeIR.series.results",
    "build_config": "plumeIR.series.prepare",
    "prepare_run": "plumeIR.series.prepare",
    "fit_spectrum": "plumeIR.series.prepare",
}

__all__ = ["__version__", *_PUBLIC]


def __getattr__(name: str):
    """Import a public name from its module on first use (PEP 562)."""
    module = _PUBLIC.get(name)
    if module is None:
        raise AttributeError(f"module 'plumeIR' has no attribute {name!r}")
    import importlib

    value = getattr(importlib.import_module(module), name)
    globals()[name] = value
    return value


def __dir__() -> list[str]:
    return sorted(set(globals()) | set(_PUBLIC))
