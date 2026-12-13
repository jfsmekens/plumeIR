"""
The moving-ratio figures of a composition analysis, drawn with
``plotting/analysis.py``: :func:`ratio_figures` returns them by file name
(``plotting/figure_sets.py`` writes any set).
"""

from __future__ import annotations

import logging
from typing import TYPE_CHECKING, Sequence

import numpy as np
import pandas as pd
from matplotlib.figure import Figure

from plumeIR.plotting.style import (
    ANNOTATION_SIZE, LINESTYLES, MARKERS, discrete_colors, style_context,
)
from plumeIR.analysis.data import is_mass_only
from plumeIR.analysis.ratios import (
    moving_ratio, pooled_ratio, quoted_error, series_ratios, window_spread,
)
from plumeIR.constants import gas_color
from plumeIR.exceptions import PlumeIRError
from plumeIR.labels import pretty
from plumeIR.plotting.analysis import (
    MAX_LEGEND_ENTRIES, plot_moving_ratio, plot_series_ratios, plot_window_quality,
    plot_window_scatter, limit_series_axis, limit_to_constrained, ratio_label, well_constrained,
    width_label,
)
from plumeIR.plotting.coloring import NEUTRAL, PointColors, add_colorbar, point_colors
from plumeIR.quantities import SPECIES, QuantityError, QuantityTable

if TYPE_CHECKING:
    from plumeIR.analysis.data import CompositionTable
    from plumeIR.analysis.ratios import MovingRatio

logger = logging.getLogger(__name__)

#: Subfolder of the figures that say whether the model holds, not what the
#: result is.
DIAGNOSTICS_DIR = "diagnostics"


def _stamp(comp: "CompositionTable", at: int) -> str:
    """The time of spectrum ``at`` to the second, or its id."""
    t = comp.time[at]
    return comp.spectrum_id[at] if pd.isna(t) else t.strftime("%Y-%m-%d %H:%M:%S")


def default_pairs(comp: "CompositionTable", reference: str | None = None) -> list[tuple[str, str]]:
    """
    ``(y, x)`` pairs: every gas and aerosol against the reference gas.

    The reference defaults to SO2 when present, else the first gas.
    """
    gases = comp.gases
    if reference is None:
        reference = "SO2" if "SO2" in gases else (gases[0] if gases else None)
    if reference not in gases:
        raise PlumeIRError(f"reference {reference!r} is not a gas of the table (gases: {gases})")
    return [(g, reference) for g in comp.species if g != reference]


def _series_slug(k: int, n: int) -> str:
    """File-name suffix of the k-th of n series (none for a single series)."""
    return "" if n == 1 else f"_run{k + 1:02d}"


def _colors(comp: "CompositionTable", color_by: str | None,
            quantities: QuantityTable | None) -> tuple[PointColors | None, bool]:
    """
    ``(colours by a quantity or None, whether by species)`` of a ``color_by``
    choice.  A name the series does not have is logged, not raised: the series
    of a comparison need not all have it.
    """
    if color_by is None or color_by.lower() == "none" or not len(comp):
        return None, False
    if color_by.lower() == SPECIES:
        return None, True
    try:
        q = (quantities or QuantityTable()).resolve(color_by, comp.spectrum_id)
    except QuantityError as exc:
        logger.warning("ratio colours: %s", exc)
        return None, False
    colors = point_colors(q)
    if colors is None:
        logger.warning("ratio colours: the series has no values for %r; drawn in one colour",
                       color_by)
    return colors, False


def ratio_figures(
    comp: "CompositionTable",
    *,
    pairs: Sequence[tuple[str, str]] | None = None,
    reference: str | None = None,
    widths: Sequence[float] = (1.0, 5.0),
    unit: str = "minutes",
    placement: str = "centred",
    excess: bool = False,
    time: str = "clock",
    quantiles: tuple[float, float] = (0.05, 0.95),
    pooled_width: float | None = None,
    color_by: str | None = None,
    quantities: QuantityTable | None = None,
) -> dict[str, Figure]:
    """
    The moving-ratio figures of a composition table.

    Moving-window curves are drawn **per series**, each on its own time axis;
    series are compared through ``analysis_series.png`` (each series' line with
    the spread of its window slopes), never by overlaying curves, which
    leaves short series a sliver of a long axis (decided with the developer,
    2026-11-16).

    Parameters
    ----------
    comp : CompositionTable
    pairs : sequence of (y, x) or None
        Ratios to draw; every gas against ``reference`` when ``None``.
    reference : str or None
        See :func:`default_pairs`.
    widths : sequence of float
        Window widths, one curve each; the first also sets the spread in
        ``analysis_series.png`` and the window scatter.
    unit, placement, excess
        As for :func:`~plumeIR.analysis.ratios.moving_ratio`.
    time : {'clock', 'elapsed'}
        Time axis of the per-series figures (elapsed from each series' start).
    quantiles : (float, float)
        Of the window slopes, for the spread.
    pooled_width : float or None
        Window of :func:`~plumeIR.analysis.ratios.pooled_ratio`, in
        ``unit``, drawn as a dash-dot line in the per-series figures and as
        open diamonds in ``analysis_series.png``, with its jackknife error;
        none when ``None`` (the analysis's default since 2026-12-12).
    color_by : str or None
        Colour of the window scatter's points: a quantity's name
        (``plumeIR.quantities``), ``species`` or ``none``.
    quantities : QuantityTable or None
        The series' quantities, for ``color_by``.

    Returns
    -------
    dict of str to Figure
        By file name (:func:`~plumeIR.plotting.figure_sets.save_figures`).
        Per pair and series ``analysis_ratio_<y>_<x>[_runNN].png`` (the ratio
        against time; the suffix numbers series in time order
        when there are several) and
        ``diagnostics/window_quality_<y>_<x>[_runNN].png`` (the windows' MSWD and
        plume span), and per pair
        ``analysis_window_<y>_<x>.png`` (the first width's window around the
        spectrum with the most ``x``); with two or more series (else segments)
        ``analysis_series.png``.
    """
    if not widths:
        raise PlumeIRError("widths must hold at least one window width")
    pairs = default_pairs(comp, reference) if pairs is None else list(pairs)
    figures: dict[str, Figure] = {}
    colors = discrete_colors(len(widths))
    labels = list(pd.unique(comp.series))
    by = "series" if len(labels) >= 2 else ("segment" if len(np.unique(comp.segment)) >= 2 else None)
    first_mr: dict[tuple[str, str], "MovingRatio"] = {}
    by_value, by_species = _colors(comp, color_by, quantities)

    def save(fig: Figure, name: str) -> None:
        figures[name] = fig

    with style_context():
        for y, x in pairs:
            per_series = series_ratios(comp, y, x, excess=excess)
            pool = (None if pooled_width is None else
                    pooled_ratio(comp, y, x, pooled_width, unit=unit, excess=excess))
            mrs = [moving_ratio(comp, y, x, w, unit=unit, placement=placement, excess=excess)
                   for w in widths]
            first_mr[(y, x)] = mrs[0]
            for k, name in enumerate(labels):
                mask = comp.series == name
                t0 = None if comp.time[mask].isna().any() else comp.time[mask].min()
                ref = per_series.loc[name]
                fig = Figure(figsize=(10.0, 4.2), layout="constrained")
                ax = fig.add_subplot()
                fig_q = Figure(figsize=(10.0, 4.2), layout="constrained")
                quality = fig_q.subplots(2, 1, sharex=True)
                for i, mr in enumerate(mrs):
                    sub = mr.select(mask)
                    style = dict(time=time, t0=t0, color=colors[i],
                                 linestyle=LINESTYLES[i % len(LINESTYLES)])
                    plot_moving_ratio(sub, bar_row=i, legend=False, **style, ax=ax)
                    plot_window_quality(sub, "mswd", **style, ax=quality[0])
                    plot_window_quality(sub, "x_span_snr", **style, ax=quality[1])
                if np.isfinite(ref.slope):
                    ax.axhline(ref.slope, color="0.35", ls=":", lw=1.2, zorder=1,
                               label=f"series {ref.slope:.4g} ± "
                                          f"{quoted_error(per_series.loc[[name]])[0]:.2g}")
                pr = None if pool is None else pool.loc[name]
                limit_to_constrained(ax, [mr.select(mask) for mr in mrs],
                                     (ref.slope,) if pr is None else (ref.slope, pr.slope))
                if pr is not None and np.isfinite(pr.slope):
                    ax.axhline(pr.slope, color="0.35", ls="-.", lw=1.0, zorder=1,
                               label=f"pooled ({width_label(pooled_width, unit)}) "
                                          f"{pr.slope:.4g} ± "
                                          f"{quoted_error(pool.loc[[name]])[0]:.2g}")
                quality[0].set_xlabel("")
                n_entries = len(ax.get_legend_handles_labels()[0])
                if 2 <= n_entries <= MAX_LEGEND_ENTRIES:
                    ax.legend(loc="lower left", bbox_to_anchor=(0.0, 1.0), frameon=False,
                              ncol=min(n_entries, 4), fontsize=ANNOTATION_SIZE + 1)
                which = f" — {name}" if len(labels) > 1 else ""
                fig.suptitle(f"Moving-window ratio {pretty(y)}/{pretty(x)}{which} ({placement}; "
                             f"band ±1σ, scaled by √MSWD above 1)")
                slug = f"{y}_{x}{_series_slug(k, len(labels))}.png"
                save(fig, f"analysis_ratio_{slug}")
                fig_q.suptitle(f"Windows of {pretty(y)}/{pretty(x)}{which}: scatter and plume")
                save(fig_q, f"{DIAGNOSTICS_DIR}/window_quality_{slug}")

            xv, _ = comp.column(x, excess)
            if np.isfinite(xv).any():
                at = int(np.nanargmax(xv))
                fig = Figure(figsize=(6.4, 4.4), layout="constrained")
                ax = fig.add_subplot()
                # Neutral window points under the ringed, coloured ones.
                base = (NEUTRAL if by_value is not None else
                        gas_color(y) if by_species else colors[0])
                plot_window_scatter(comp, mrs[0], at, color=base, colors=by_value, ax=ax)
                if by_value is not None:
                    add_colorbar(fig, ax, by_value.norm, by_value.label, by_value.is_time,
                                 extend=by_value.extend)
                ax.legend(loc="lower right", fontsize=ANNOTATION_SIZE)
                ax.set_title(f"{width_label(mrs[0].width, unit)} {placement} window at "
                             f"{_stamp(comp, at)}", fontsize=9, loc="left")
                save(fig, f"analysis_window_{y}_{x}.png")

        if by is not None and pairs:
            fig = Figure(figsize=(6.4, 2.7 * len(pairs)), layout="constrained")
            axes = np.atleast_1d(fig.subplots(len(pairs), 1, sharex=True, squeeze=False)[:, 0])
            pc = discrete_colors(len(pairs))
            lo, hi = quantiles
            for i, (ax, (y, x)) in enumerate(zip(axes, pairs)):
                mr = first_mr[(y, x)]
                line = series_ratios(comp, y, x, by=by, excess=excess)
                spread = window_spread(mr, by=by, quantiles=quantiles)
                pooled = (None if pooled_width is None else
                          pooled_ratio(comp, y, x, pooled_width, unit=unit, by=by, excess=excess))
                plot_series_ratios(line, ax=ax, time=time,
                                   color=pc[i], marker=MARKERS[i % len(MARKERS)],
                                   label=f"{by} line ±1σ",
                                   spread=spread,
                                   spread_label=(f"{width_label(mr.width, mr.unit)} windows: "
                                                 f"median, {lo:.0%}-{hi:.0%}"),
                                   pooled=pooled,
                                   pooled_label=(None if pooled_width is None else
                                                 f"pooled ({width_label(pooled_width, unit)}) ±1σ"))
                limit_series_axis(ax, line, spread, window_spread(
                    well_constrained(mr), by=by, quantiles=quantiles), pooled)
                ax.set_ylabel(ratio_label(y, x, excess,
                                          is_mass_only(y) or is_mass_only(x)))
                if ax is not axes[-1]:
                    ax.set_xlabel("")
            axes[0].legend(loc="lower left", bbox_to_anchor=(0.0, 1.0), frameon=False,
                           ncol=3, fontsize=ANNOTATION_SIZE + 1)
            fig.suptitle(f"Ratio per {by}")
            save(fig, "analysis_series.png")
    return figures
