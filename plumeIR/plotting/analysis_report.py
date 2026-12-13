"""
The figures of a composition analysis (``plumeIR.analysis.report``), for
``plumeIR analyse``.

:func:`analysis_figures` returns, per series, the molar composition (donut
beside the stacked fractions), the rank table and, through
:func:`plumeIR.plotting.moving_ratios.ratio_figures`, the moving-ratio
figures per pair; with two or more series, their donuts side by side and
their ratios.  The overview page is a layout's
(:func:`plumeIR.layouts.overview.overview_figures`), so not here
(developer, 2026-12-11: plotting imports no layout).  Each series is drawn from its own composition table, never from
the series stacked into one, since series may overlap in time (the same spectra
under two configs).  Figures are built with
``matplotlib.figure.Figure``; no pyplot, no window.
"""

from __future__ import annotations

import logging

import numpy as np
import pandas as pd
from matplotlib.figure import Figure

from plumeIR.plotting.style import ANNOTATION_SIZE, MARKERS, style_context
from plumeIR.analysis.data import is_mass_only
from plumeIR.analysis.ratios import moving_ratio, pooled_ratio, series_ratios, window_spread
from plumeIR.analysis.report import AnalysisSettings, SeriesAnalysis
from plumeIR.plotting.analysis import (
    plot_series_ratios, limit_series_axis, ratio_label, well_constrained,
)
from plumeIR.plotting.moving_ratios import DIAGNOSTICS_DIR, ratio_figures
from plumeIR.plotting.xgas import check_color_by, xgas_figures
from plumeIR.plotting.components import (
    plot_composition_donut, plot_rank, plot_stacked_fractions, gas_colors,
)

logger = logging.getLogger(__name__)

#: Donuts per row in the comparison of series.
DONUTS_PER_ROW = 4


def series_folder(analyses: list[SeriesAnalysis], analysis: SeriesAnalysis) -> str:
    """
    Where a series' figures go, relative to the output folder: nowhere of
    its own for a single series, ``<label>/`` among several.
    """
    return "" if len(analyses) == 1 else f"{analysis.label}/"


def analysis_figures(analyses: list[SeriesAnalysis],
                     settings: AnalysisSettings) -> dict[str, Figure]:
    """
    The figures of a composition analysis.

    Parameters
    ----------
    analyses : list of SeriesAnalysis
        From :func:`~plumeIR.analysis.report.analyse_series`.
    settings : AnalysisSettings

    Returns
    -------
    dict of str to Figure
        By file name (:func:`~plumeIR.plotting.figure_sets.save_figures`).
        Per series, under :func:`series_folder`: ``composition.png`` (donut
        and stacked fractions), ``diagnostics/rank.png``, for a solar series the figures of
        :func:`~plumeIR.plotting.xgas.xgas_figures` (Xgas in time, ΔX),
        and the figures of
        :func:`~plumeIR.plotting.moving_ratios.ratio_figures` (moving
        ratio and one window, per pair).  With several series, at the top:
        ``composition_series.png`` (the donuts side by side) and
        ``ratios_series.png`` (each series' line and window spread, and its
        pooled ratio with ``settings.pooled``, in the order given when the
        series overlap in time).
    """
    figures: dict[str, Figure] = {}
    w = f"{settings.width:g}-{'min' if settings.unit == 'minutes' else 'spectra'}"
    every = sorted({g for a in analyses for g in a.gases})
    colors = gas_colors(every)

    single = len(analyses) == 1
    with style_context():
        for a in analyses:
            # Several series: each in its own subfolder, from its own table (series
            # may overlap in time, e.g. the same spectra under two configs).
            here = series_folder(analyses, a)
            # Molar over the gases (two or more), by mass over every species
            # (when there are aerosols).
            kinds = ([(False, "composition.png", "Molar composition of the measured gases")]
                     if len(a.molar_gases) >= 2 else [])
            if a.aerosols:
                kinds.append((True, "composition_mass.png",
                              "Mass composition of the measured gases and aerosols"))
            for mass, name, title in kinds:
                fig = Figure(figsize=(14.0, 5.6), layout="constrained")
                gs = fig.add_gridspec(1, 2, width_ratios=[1.25, 2.0])
                plot_composition_donut(a.composition, ax=fig.add_subplot(gs[0]), colors=colors,
                                       mass=mass)
                ax = fig.add_subplot(gs[1])
                plot_stacked_fractions(a.moving, colors=colors, mass=mass, ax=ax)
                ax.set_title(f"{w} centred windows; band edges are cumulative fractions, "
                             "smallest at the bottom", fontsize=9, loc="left")
                fig.suptitle(f"{title}: {a.label} (all-gas fit; moving: {w} windows)")
                figures[here + name] = fig

            if a.rank is not None:
                fig = Figure(figsize=(6.4, 4.4), layout="constrained")
                ax = fig.add_subplot()
                plot_rank(a.rank, color=colors[a.reference], ax=ax)
                ax.plot([], [], "_", ms=12, mew=2, color="k",
                        label="expected from noise alone")
                ax.legend(fontsize=ANNOTATION_SIZE + 1)
                ax.set_title(f"{a.label}: what each further component of the gases "
                             "explains (one offset per series); labels: removed / expected",
                             fontsize=9)
                figures[f"{here}{DIAGNOSTICS_DIR}/rank.png"] = fig

            if a.xgas is not None:
                figures.update({here + k: f for k, f in xgas_figures(
                    a.xgas, a.label, quantities=a.quantities,
                    color_by=check_color_by(settings.xgas_color_by, a.quantities)).items()})

            pairs = [(g, a.reference) for g in a.gases if g != a.reference]
            figures.update({here + k: f for k, f in ratio_figures(
                a.comp, pairs=pairs, widths=(settings.width,), unit=settings.unit,
                pooled_width=settings.width if settings.pooled else None,
                color_by=settings.ratio_color_by or a.color_by,
                quantities=a.quantities).items()})

        if not single:
            n = len(analyses)
            cols = min(n, DONUTS_PER_ROW)
            rows = int(np.ceil(n / cols))
            fig = Figure(figsize=(5.2 * cols, 5.6 * rows), layout="constrained")
            axes = np.atleast_1d(fig.subplots(rows, cols, squeeze=False)).ravel()
            mass = any(len(a.molar_gases) < 2 for a in analyses)
            for ax, a in zip(axes, analyses):
                plot_composition_donut(a.composition, colors=colors, mass=mass, ax=ax)
                ax.set_title(f"{a.label}\n{a.comp.time.min():%Y-%m-%d %H:%M}",
                             fontsize=ANNOTATION_SIZE + 2)
            for ax in axes[n:]:
                ax.set_axis_off()
            fig.suptitle(f"{'Mass' if mass else 'Molar'} composition per series (fractions of "
                         f"each series' measured {'species' if mass else 'gases'})")
            figures["composition_series.png"] = fig
            fig = _series_figure(analyses, settings, colors)
            if fig is not None:
                figures["ratios_series.png"] = fig
    return figures


def _overlap(analyses: list[SeriesAnalysis]) -> bool:
    """Whether any two series share a stretch of time."""
    spans = sorted((a.comp.time.min(), a.comp.time.max()) for a in analyses)
    return any(nxt[0] <= prev[1] for prev, nxt in zip(spans, spans[1:]))


def _series_figure(analyses: list[SeriesAnalysis], settings: AnalysisSettings,
                 colors: dict) -> Figure | None:
    """
    Each series' ratios against the reference: series line ±1σ, the spread of its
    moving-window slopes, and with ``settings.pooled`` its pooled ratio, every
    series computed from its own table.  Series that overlap in time are drawn in the order given.
    """
    ref = analyses[0].reference
    if any(a.reference != ref for a in analyses):
        logger.warning("series have different reference gases: no ratio comparison drawn")
        return None
    gases = [g for g in analyses[0].gases if g != ref and all(g in a.gases for a in analyses)]
    if not gases:
        return None
    by_order = _overlap(analyses)
    w, unit = settings.width, settings.unit
    fig = Figure(figsize=(6.4 if not by_order else 1.6 * len(analyses) + 3.0,
                          2.7 * len(gases)), layout="constrained")
    axes = np.atleast_1d(fig.subplots(len(gases), 1, sharex=True, squeeze=False)[:, 0])
    for i, (ax, g) in enumerate(zip(axes, gases)):
        line = pd.concat([series_ratios(a.comp, g, ref, unit=unit)
                          .rename(index=lambda _: a.label)
                          for a in analyses])
        moving = {a.label: moving_ratio(a.comp, g, ref, w, unit=unit) for a in analyses}
        spread, trusted = (
            pd.concat([window_spread(keep(mr)).rename(index=lambda _: label)
                       for label, mr in moving.items()])
            for keep in (lambda mr: mr, well_constrained))
        pooled = (pd.concat([pooled_ratio(a.comp, g, ref, w, unit=unit)
                             .rename(index=lambda _: a.label) for a in analyses])
                  if settings.pooled else None)
        plot_series_ratios(line, ax=ax, color=colors[g], marker=MARKERS[i % len(MARKERS)],
                           label="series line ±1σ", spread=spread, pooled=pooled,
                           spread_label=f"{w:g} {'min' if unit == 'minutes' else 'spectra'} "
                                        "windows: median, 5%-95%",
                           pooled_label="pooled ±1σ", by_order=by_order)
        limit_series_axis(ax, line, spread, trusted, pooled)
        ax.set_ylabel(ratio_label(g, ref, mass=is_mass_only(g)))
        if ax is not axes[-1]:
            ax.set_xlabel("")
    axes[0].legend(loc="lower left", bbox_to_anchor=(0.0, 1.0), frameon=False, ncol=3,
                   fontsize=ANNOTATION_SIZE + 1)
    fig.suptitle("Ratios per series" + (" (series overlap in time: in the order given)" if by_order else ""))
    return fig
