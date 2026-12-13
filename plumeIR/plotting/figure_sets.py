"""
The standard figure sets: every figure plumeIR writes, returned as
``{file name: Figure}`` and never written here (the plot contract,
:mod:`plumeIR.plotting`).

A figure set is built only from plot functions.  The two pages a layout
draws, the run's ``canvas.png`` and an analysis' ``overview.png``, come from
the layout itself (:func:`plumeIR.layouts.canvas.canvas_figure`,
:func:`plumeIR.layouts.overview.overview_figures`; developer,
2026-12-11), since plotting imports no layout.  The command line writes both;
a notebook calls the same functions and gets figures back.

- :func:`run_figures`: what ``--save-plots`` writes besides the canvas:
  the last spectrum's fit per window, the time series, each ratio.
- :func:`fit_figures`: one spectrum's fit, one figure per window.
- :func:`analysis_figures`: what ``plumeIR analyse`` writes besides the
  overview pages (composition, rank, moving ratios, Xgas).
- :func:`ratio_figures`: the moving-ratio figures of one composition table.
- :func:`preprocess_figures`, :func:`xgas_figures`.
- :func:`save_figures`: writes any of them.

File names may hold a folder (``diagnostics/rank.png``,
``<series>/composition.png``), created on writing.
"""

from __future__ import annotations

import logging
import re
from pathlib import Path
from typing import TYPE_CHECKING, Mapping

import numpy as np

from plumeIR.plotting.analysis_report import analysis_figures
from plumeIR.plotting.fit import continuum_label, plot_fit
from plumeIR.plotting.preprocess import preprocess_figures
from plumeIR.plotting.ratio import plot_ratio, ratio_scope
from plumeIR.plotting.moving_ratios import ratio_figures
from plumeIR.plotting.series import default_series, plot_series
from plumeIR.plotting.style import SPECTRUM_SIZE, style_context
from plumeIR.plotting.xgas import xgas_figures

if TYPE_CHECKING:
    from matplotlib.figure import Figure

    from plumeIR.retrieval.results import FitResult
    from plumeIR.series.results import SeriesResults

logger = logging.getLogger(__name__)

__all__ = ["analysis_figures", "fit_figures", "preprocess_figures", "ratio_figures",
           "run_figures", "save_figures", "xgas_figures"]


def fit_figures(
    fits: Mapping[str, "FitResult"],
    *,
    geometry=None,
    spec_type=None,
    titles: Mapping[str, str] | None = None,
    heading: str | None = None,
    names: str = "fit_{window}.png",
    figure=None,
) -> dict[str, "Figure"]:
    """
    One spectrum's fits, one figure per window
    (:func:`~plumeIR.plotting.fit.plot_fit`).

    Parameters
    ----------
    fits : mapping of str to FitResult or StoredFit
        By window label: ``SeriesResults.fits(k)``, or a subset of it.
    geometry : GeometryConfig or None
        Names the dashed line (:func:`~plumeIR.plotting.fit.continuum_label`).
    spec_type : SpectrumType or None
        Of the spectrum (the y label): ``SeriesResults.spec_type(k)``.
    titles : mapping or None
        Titles by window (:func:`~plumeIR.plotting.fit.window_titles`); the
        label when missing.
    heading : str or None
        Figure title over each, e.g. ``'Last spectrum: <id>'``; none when
        ``None``.
    names : str
        File name of each figure, with ``{window}`` and ``{spectrum}`` (the
        spectrum's id, characters other than letters, digits, ``-`` and
        ``.`` replaced by ``_``).
    figure : callable or None
        Makes each empty figure, called as ``figure(figsize=, layout=)``:
        ``matplotlib.pyplot.figure`` for windows; ``None`` for plain figures.

    Returns
    -------
    dict of str to Figure
    """
    titles = titles or {}
    figures: dict[str, Figure] = {}
    with style_context():
        for w, fr in fits.items():
            fig, _ = plot_fit(fr, spec_type=spec_type, title=titles.get(w, w),
                              continuum_label=continuum_label(geometry),
                              fig=None if figure is None else figure(
                                  figsize=SPECTRUM_SIZE, layout="constrained"))
            if heading:
                fig.suptitle(heading)
            spectrum = re.sub(r"[^\w.-]", "_", str(fr.spectrum_id))
            figures[names.format(window=w, spectrum=spectrum)] = fig
    return figures


def run_figures(
    results: "SeriesResults",
    *,
    fits: Mapping[str, "FitResult"] | None = None,
    spec_type=None,
    titles: Mapping[str, str] | None = None,
    keep: np.ndarray | None = None,
    highlight: int | None = None,
    color_by: str | None = None,
    regression: str | None = None,
    note: str = "",
) -> dict[str, "Figure"]:
    """
    The figures of a series, besides the canvas: every spectrum shown and
    regressed (the whole-series form).

    Parameters
    ----------
    results : SeriesResults
        A live run's, or a finished series' (``load_results``).
    fits : mapping of str to FitResult or None
        One spectrum's fits by window, drawn as ``fit_<window>.png`` (the
        run's last spectrum); none when ``None``.
    spec_type : SpectrumType or None
        Of that spectrum (the fit's y label).
    titles : mapping or None
        Fit titles by window (:func:`~plumeIR.plotting.fit.window_titles`).
    keep : numpy.ndarray of bool or None
        Spectra a filter keeps (input order); the rest faint, not regressed.
    highlight : int or None
        Spectrum ringed in the ratios (the run's last).
    color_by : str or None
        Colour of the ratio points (:func:`~plumeIR.plotting.ratio.plot_ratio`).
    regression : str or None
        ``results.regression`` when ``None``.
    note : str
        The filter's description, under the time series and in the ratios'
        key.

    Returns
    -------
    dict of str to Figure
        ``fit_<window>.png``, ``timeseries.png``, ``ratio_<y>_<x>.png``.
    """
    titles = titles or {}
    regression = regression or results.regression
    figures: dict[str, Figure] = {}
    with style_context():
        if fits:
            last = next(iter(fits.values())).spectrum_id
            figures.update(fit_figures(fits, geometry=results.geometry, spec_type=spec_type,
                                       titles=titles, heading=f"Last spectrum: {last}"))
        if default_series(results.quantities, results.spectrum_ids):
            fig, _ = plot_series(results.quantities, ids=results.spectrum_ids, keep=keep,
                                 acquired=results.acquired_ids, note=note)
            figures["timeseries.png"] = fig
        scope = ratio_scope(regression, results.n_received, described=note or None)
        for pair in results.ratios:
            fig, _ = plot_ratio(results, *pair, regression=regression, keep=keep,
                                highlight=highlight, color_by=color_by, scope=scope)
            figures[f"ratio_{pair[0]}_{pair[1]}.png"] = fig
    return figures


def save_figures(figures: Mapping[str, "Figure"], out_dir: str | Path,
                 fmt: str | None = None) -> list[Path]:
    """
    Write a figure set.

    Parameters
    ----------
    figures : mapping of str to Figure
        By file name, relative to ``out_dir``; a folder in the name is
        created.
    out_dir : str or Path
        Created if missing.
    fmt : str or None
        A format (``'pdf'``, ``'svg'`` ...) replacing each name's suffix;
        the names' own (PNG) when ``None``.

    Returns
    -------
    list of Path
        In the order of ``figures``.
    """
    out_dir = Path(out_dir)
    written: list[Path] = []
    with style_context():
        for name, fig in figures.items():
            path = out_dir / name
            if fmt is not None:
                path = path.with_suffix("." + fmt.lstrip("."))
            path.parent.mkdir(parents=True, exist_ok=True)
            fig.savefig(path)
            written.append(path)
    if written:
        logger.info("figures: %d written to %s", len(written), out_dir)
    return written
