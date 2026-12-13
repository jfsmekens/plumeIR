"""plumeIR.plotting — plot functions, their style and axis helpers.

The contract (2026-12-09): a plot function takes library data (a fit, a
series' results, an analysis) and ``ax=None``.  Without axes it creates a
``matplotlib.figure.Figure`` at the house size; it returns ``(fig, ax)``.
It never calls ``pyplot``, shows or saves anything, and knows nothing of a
layout, a live run, a selected spectrum or a command-line flag.

A figure set (``run_figures``, ``analysis_figures``, ...) returns
``{file name: Figure}`` built from plot functions; :func:`save_figures`
writes one.  The style helpers are imported with the package; every plot
function and figure set is loaded on first use, so ``import plumeIR.plotting``
does not import every plot module (PEP 562)::

    from plumeIR.plotting import plot_fit, plot_ratio, plot_series
"""

from plumeIR.plotting.style import (
    add_top_axis, apply_style, gas_cmap, new_figure, save_figure, style_context,
)

#: Public name → module that defines it (loaded by ``__getattr__``).
_PUBLIC = {
    # one spectrum, one fit
    "plot_spectrum": "plumeIR.plotting.spectrum",
    "plot_fit": "plumeIR.plotting.fit",
    "FitPlot": "plumeIR.plotting.fit",
    # a series' results
    "plot_series": "plumeIR.plotting.series",
    "ScaledSeriesPlot": "plumeIR.plotting.series",
    "plot_ratio": "plumeIR.plotting.ratio",
    "RatioPlot": "plumeIR.plotting.ratio",
    "plot_scatter": "plumeIR.plotting.scatter",
    # composition analysis
    "plot_moving_ratio": "plumeIR.plotting.analysis",
    "plot_window_quality": "plumeIR.plotting.analysis",
    "plot_series_ratios": "plumeIR.plotting.analysis",
    "plot_window_scatter": "plumeIR.plotting.analysis",
    "plot_moving_composition": "plumeIR.plotting.components",
    "plot_rank": "plumeIR.plotting.components",
    "plot_residuals": "plumeIR.plotting.components",
    "plot_ratio_estimates": "plumeIR.plotting.components",
    "plot_composition_donut": "plumeIR.plotting.components",
    "plot_stacked_fractions": "plumeIR.plotting.components",
    # solar Xgas
    "plot_plume_reference": "plumeIR.plotting.xgas",
    "plot_xgas": "plumeIR.plotting.xgas",
    "plot_delta_x": "plumeIR.plotting.xgas",
    # whole-spectrum preprocessing
    "plot_preprocess_spectrum": "plumeIR.plotting.preprocess",
    "plot_registration": "plumeIR.plotting.preprocess",
    "plot_background": "plumeIR.plotting.preprocess",
    "plot_relative": "plumeIR.plotting.preprocess",
    "plot_preprocess_series": "plumeIR.plotting.preprocess",
    "plot_preprocess_scatter": "plumeIR.plotting.preprocess",
    # figure sets
    "run_figures": "plumeIR.plotting.figure_sets",
    "fit_figures": "plumeIR.plotting.figure_sets",
    "analysis_figures": "plumeIR.plotting.figure_sets",
    "ratio_figures": "plumeIR.plotting.figure_sets",
    "preprocess_figures": "plumeIR.plotting.figure_sets",
    "xgas_figures": "plumeIR.plotting.figure_sets",
    "save_figures": "plumeIR.plotting.figure_sets",
}

__all__ = ["add_top_axis", "apply_style", "gas_cmap", "new_figure", "save_figure",
           "style_context", *_PUBLIC]


def __getattr__(name: str):
    """Import a public name from its module on first use (PEP 562)."""
    module = _PUBLIC.get(name)
    if module is None:
        raise AttributeError(f"module 'plumeIR.plotting' has no attribute {name!r}")
    import importlib

    value = getattr(importlib.import_module(module), name)
    globals()[name] = value
    return value


def __dir__() -> list[str]:
    return sorted(set(globals()) | set(_PUBLIC))
