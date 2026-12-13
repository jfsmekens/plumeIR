"""
Plots of the composition analysis (``plumeIR.analysis``).

Plot functions follow the plot contract (:mod:`plumeIR.plotting`): library data in, ``ax=None`` draws a new figure, ``(fig, ax)`` returned,
no pyplot.  ``plotting/moving_ratios.py`` builds the standard set with
them; a layout calls them into its own panels.

- :func:`plot_moving_ratio`: a moving-window ratio against time, with its
  ±1σ band, and its window shown three ways (developer, 2026-12-11): a grey
  scale bar of the width, bottom right; the stretches where a window is cut
  short by the start or end of a segment, hatched; and, for a selected
  point, a grey span over its window.  Optionally the series' own line.
- :func:`plot_window_quality`: the windows' MSWD or plume leverage
  (``x_span_snr``) against time, to stack under the ratio.
- :func:`plot_series_ratios`: one ratio per series or segment against time, with
  the spread of its moving-window slopes, for comparing series and days.
  Moving-window curves are drawn per series, never overlaid across series.
- :func:`plot_window_scatter`: the points of one window with its line, the
  rest of the series faint behind: what lies behind one point of the curve.

**Time axis.** ``time='clock'`` plots the acquisition time as stamped in
the spectra (the instrument clock; no time zone is applied);
``time='elapsed'`` plots minutes since ``t0`` (the first spectrum unless
given, so several curves share an origin).  A table without times falls
back to the spectrum number.  A gap between acquisition segments breaks
every line.

**Error band.** The quoted slope error, i.e. the ODR internal error scaled
by √MSWD where MSWD > 1 (:func:`plumeIR.regression.york_fit`), so the band
is the real uncertainty of the line; the MSWD panel shows how much of it is
excess scatter.
"""

from __future__ import annotations

from dataclasses import replace
from typing import TYPE_CHECKING, Sequence

import numpy as np
import pandas as pd
from matplotlib.transforms import blended_transform_factory, offset_copy

from plumeIR.plotting.scatter import draw_faint, draw_fit_line, draw_points
from plumeIR.plotting.style import (
    ANNOTATION_SIZE, PANEL_SIZE, SPECTRUM_SIZE, axes_or_new, discrete_colors, lighten,
    style_context,
)
from plumeIR.analysis.data import is_mass_only
from plumeIR.analysis.ratios import quoted_error, window_extent, window_indices
from plumeIR.exceptions import PlumeIRError
from plumeIR.labels import pretty
from plumeIR.plotting.coloring import PointColors
from plumeIR.plotting.time_axis import break_segments, format_time_axis, time_values

if TYPE_CHECKING:
    from matplotlib.axes import Axes
    from matplotlib.figure import Figure

    from plumeIR.analysis.data import CompositionTable
    from plumeIR.analysis.ratios import MovingRatio

#: Legends are dropped beyond this many entries (house style).
MAX_LEGEND_ENTRIES = 12

#: Series lines are annotated with their MSWD up to this many series.
MAX_ANNOTATED_SERIES = 12
#: Fraction of the band alpha (house style keeps bands light).
_BAND_ALPHA = 0.35

#: A window whose slope error is above this many times its curve's median does
#: not set a moving-ratio axis.  5 drops none of the layer validation series'
#: windows (errors there stay within 2× the median) and 16% of those of a
#: thin-plume solar series (Stromboli, 2021-03-12), where they reach 1e7×.
POORLY_CONSTRAINED: float = 5.0

_QUALITY_LABELS = {"mswd": "MSWD", "x_span_snr": "Plume span / x error"}

#: The window's marks (developer, 2026-12-11, chosen from six drawn variants): the scale bar's grey, its height in axes fraction and
#: the step between stacked bars; the grey and opacity of a selected point's
#: window (as the overview shades it); the hatching of cut-short windows.
SCALE_BAR_COLOR, SCALE_BAR_Y, SCALE_BAR_STEP = "0.25", 0.06, 0.08
SELECTED_WINDOW_COLOR, SELECTED_WINDOW_ALPHA = "0.5", 0.25
CUT_SHORT_COLOR, CUT_SHORT_HATCH = "0.6", "///"
CUT_SHORT_LABEL = "window cut short"


def ratio_label(y: str, x: str, excess: bool = False, mass: bool = False) -> str:
    """Axis label of the ratio ``y / x``: molar, or by mass (g g⁻¹)."""
    unit = "g g$^{-1}$" if mass else "mol mol$^{-1}$"
    return f"{pretty(y)}/{pretty(x)}{' excess' if excess else ''} [{unit}]"


def width_label(width: float, unit: str) -> str:
    """``'2 min'`` or ``'30 spectra'``."""
    return f"{width:g} min" if unit == "minutes" else f"{width:g} spectra"


# =============================================================================
# Plots
# =============================================================================

def plot_moving_ratio(
    mr: "MovingRatio",
    *,
    ax: "Axes | None" = None,
    time: str = "clock",
    t0: pd.Timestamp | None = None,
    color=None,
    linestyle: str = "-",
    label: str | None = None,
    band: bool = True,
    reference: float | None = None,
    reference_err: float | None = None,
    scale_bar: bool = True,
    bar_row: int = 0,
    cut_short: bool = True,
    selected: int | None = None,
    legend: bool = True,
) -> tuple["Figure", "Axes"]:
    """
    A moving-window ratio against time.

    Parameters
    ----------
    mr : MovingRatio
    ax : Axes or None
        Draws on it; a new figure if ``None``.
    time : {'clock', 'elapsed'}
    t0 : pandas.Timestamp or None
        Origin for ``'elapsed'``.
    color
        Line colour; the first discrete colour when ``None``.
    linestyle : str
    label : str or None
        Legend label; ``'<width> <placement>'`` when ``None``.
    band : bool
        Draw the ±1σ band of the slope.
    reference, reference_err : float or None
        A ratio to draw as a horizontal line (typically the series' own, from
        :func:`~plumeIR.analysis.ratios.series_ratios`), in a lighter colour,
        with its error in the legend.
    scale_bar : bool
        The window width as a grey bar with end ticks, bottom right (time
        axes only), in the curve's line style.
    bar_row : int
        Stacks the bars of several curves on one axis.
    cut_short : bool
        Hatch the stretches where the window is cut short by the start or
        end of a segment (:func:`~plumeIR.analysis.ratios.window_extent`).
    selected : int or None
        Row of ``mr.table`` whose window is shaded grey.
    legend : bool
        A legend when the axis holds two to :data:`MAX_LEGEND_ENTRIES`
        entries; ``False`` where a layout makes its own.

    Returns
    -------
    (Figure, Axes)
    """
    with style_context():
        fig, ax = axes_or_new(ax, SPECTRUM_SIZE)
        color = discrete_colors(1)[0] if color is None else color
        t = mr.table
        x, per_minute = time_values(pd.DatetimeIndex(t["time"]), time, t0)
        slope, err = t["slope"].to_numpy(float), t["slope_err"].to_numpy(float)
        xb, sb, eb = break_segments(x, t["segment"].to_numpy(), slope, err)
        if label is None:
            label = f"{width_label(mr.width, mr.unit)} {mr.placement}"
        if band:
            ax.fill_between(xb, sb - eb, sb + eb, color=lighten(color, 0.5),
                            alpha=_BAND_ALPHA, lw=0, zorder=1)
        ax.plot(xb, sb, color=color, ls=linestyle, lw=0.9, label=label, zorder=2)
        if reference is not None and np.isfinite(reference):
            txt = f"series {reference:.4g}" + (
                f" ± {reference_err:.2g}" if reference_err is not None
                and np.isfinite(reference_err) else "")
            ax.axhline(reference, color=lighten(color, 0.35), ls=":", lw=1.2, label=txt,
                       zorder=1)
        if (cut_short or selected is not None) and len(t) and np.isfinite(x).all():
            extent = window_extent(mr)
            if cut_short:
                _hatch_cut_short(ax, x, extent["cut_short"].to_numpy(),
                                 t["segment"].to_numpy())
            if selected is not None:
                row = extent.iloc[int(selected)]
                ax.axvspan(x[row["first"]], x[row["last"]], color=SELECTED_WINDOW_COLOR,
                           alpha=SELECTED_WINDOW_ALPHA, lw=0, zorder=0)
        if scale_bar and per_minute is not None and np.isfinite(x).any():
            w = mr.width * per_minute if mr.unit == "minutes" else \
                mr.width * float(np.nanmedian(np.diff(x)))
            _scale_bar(ax, float(np.nanmax(x)), w, width_label(mr.width, mr.unit),
                       linestyle, bar_row)
        ax.set_ylabel(ratio_label(mr.y, mr.x, mr.excess, mr.mass))
        format_time_axis(ax, time, per_minute)
        if legend:
            _legend(ax)
    return fig, ax


def _scale_bar(ax: "Axes", x1: float, width: float, text: str, linestyle: str,
               row: int) -> None:
    """A grey bar of ``width`` ending at ``x1``, with end ticks and its label."""
    tr = blended_transform_factory(ax.transData, ax.transAxes)
    y = SCALE_BAR_Y + SCALE_BAR_STEP * row
    x0 = x1 - width
    ax.plot([x0, x1], [y, y], color=SCALE_BAR_COLOR, ls=linestyle, lw=2.0, transform=tr,
            solid_capstyle="butt", zorder=3)
    for xe in (x0, x1):
        ax.plot([xe, xe], [y - 0.025, y + 0.025], color=SCALE_BAR_COLOR, lw=1.0,
                transform=tr, zorder=3)
    ax.text(x0, y, f"window {text} ", transform=tr, ha="right", va="center",
            fontsize=ANNOTATION_SIZE, color=SCALE_BAR_COLOR, zorder=3)


def _hatch_cut_short(ax: "Axes", x: np.ndarray, short: np.ndarray, segment: np.ndarray) -> None:
    """Hatch each run of cut-short windows within a segment; one legend entry per axis."""
    label = ("_nolegend_" if CUT_SHORT_LABEL in ax.get_legend_handles_labels()[1]
             else CUT_SHORT_LABEL)
    edges = np.flatnonzero(np.diff(np.r_[0, short.astype(int), 0]))
    for a, b in zip(edges[::2], edges[1::2]):
        # A run may span two segments (the end of one, the start of the next).
        for k in pd.unique(segment[a:b]):
            rows = a + np.flatnonzero(segment[a:b] == k)
            ax.axvspan(x[rows[0]], x[rows[-1]], facecolor="none", edgecolor=CUT_SHORT_COLOR,
                       hatch=CUT_SHORT_HATCH, lw=0, zorder=0, label=label)
            label = "_nolegend_"


def _legend(ax: "Axes") -> None:
    """The house legend rule: two to :data:`MAX_LEGEND_ENTRIES` entries."""
    n = len(ax.get_legend_handles_labels()[0])
    if 2 <= n <= MAX_LEGEND_ENTRIES:
        ax.legend(loc="lower left", bbox_to_anchor=(0.0, 1.0), frameon=False,
                  ncol=min(n, 4), fontsize=ANNOTATION_SIZE + 1)


def _constrained(slope: np.ndarray, err: np.ndarray) -> np.ndarray:
    """Slopes whose error is at most :data:`POORLY_CONSTRAINED` times the median."""
    finite = np.isfinite(slope) & np.isfinite(err)
    if not finite.any():
        return finite
    return finite & (err <= POORLY_CONSTRAINED * np.median(err[finite]))


def well_constrained(mr: "MovingRatio") -> "MovingRatio":
    """``mr`` without the slopes of its poorly constrained windows (NaN)."""
    t = mr.table.copy()
    keep = _constrained(t["slope"].to_numpy(float), t["slope_err"].to_numpy(float))
    t.loc[~keep, "slope"] = np.nan
    return replace(mr, table=t)


def limit_to_constrained(ax: "Axes", mrs: Sequence["MovingRatio"],
                         include: Sequence[float] = ()) -> int:
    """
    Set a moving-ratio axis from its well-constrained windows.

    A window with too little plume to define a line can have a slope and an
    error orders of magnitude beyond the rest, which flattens the figure.
    Windows whose slope error exceeds :data:`POORLY_CONSTRAINED` times the
    median of their curve do not set the range; they are still drawn, and those
    leaving the axis are counted on it.  Without such windows the limits are
    left to matplotlib.

    Parameters
    ----------
    ax : Axes
        With the curves already drawn (:func:`plot_moving_ratio`).
    mrs : sequence of MovingRatio
        The curves on it.
    include : sequence of float
        Values to keep in range (reference lines).

    Returns
    -------
    int
        Windows whose slope is outside the limits set.
    """
    lows, highs, slopes = [], [], []
    poor = False
    for mr in mrs:
        s, e = (mr.table[c].to_numpy(float) for c in ("slope", "slope_err"))
        finite = np.isfinite(s) & np.isfinite(e)
        if not finite.any():
            continue
        keep = _constrained(s, e)
        poor |= bool((finite & ~keep).any())
        lows.append((s - e)[keep].min())
        highs.append((s + e)[keep].max())
        slopes.append(s[np.isfinite(s)])
    if not poor:
        return 0
    extra = [v for v in include if np.isfinite(v)]
    lo, hi = min(lows + extra), max(highs + extra)
    pad = 0.05 * (hi - lo)
    lo, hi = lo - pad, hi + pad
    ax.set_ylim(lo, hi)
    s = np.concatenate(slopes)
    n_out = int(((s < lo) | (s > hi)).sum())
    if n_out:
        ax.text(0.005, 0.03, f"{n_out} poorly constrained window{'s' * (n_out > 1)} off the axis",
                transform=ax.transAxes, ha="left", va="bottom", fontsize=ANNOTATION_SIZE,
                color="0.35", zorder=4,
                bbox=dict(facecolor="w", edgecolor="none", alpha=0.8, pad=1))
    return n_out


def limit_series_axis(ax: "Axes", table: pd.DataFrame, spread: pd.DataFrame,
                      trusted: pd.DataFrame, pooled: pd.DataFrame | None = None) -> int:
    """
    Set the axis of :func:`plot_series_ratios` from well-constrained values.

    The spread of a series' window slopes can be set by windows with hardly any
    plume.  The range here comes from the lines, the pooled ratios and the spread
    of the well-constrained windows; a bar running beyond it is cut and counted.

    Parameters
    ----------
    ax : Axes
        Already drawn.
    table, spread : pandas.DataFrame
        As drawn.
    pooled : pandas.DataFrame or None
        As drawn; ``None`` when none is.
    trusted : pandas.DataFrame
        The spread of :func:`well_constrained` windows.

    Returns
    -------
    int
        Series with a value beyond the limits; 0 leaves the axis alone.
    """
    parts = [trusted["lower"].to_numpy(float), trusted["upper"].to_numpy(float)]
    drawn = [spread["lower"].to_numpy(float), spread["upper"].to_numpy(float)]
    for t in (table, *([] if pooled is None else [pooled])):
        s, e = t["slope"].to_numpy(float), np.nan_to_num(quoted_error(t))
        keep = _constrained(s, e)
        parts += [np.where(keep, s - e, np.nan), np.where(keep, s + e, np.nan)]
        drawn.append(s)
    values = np.concatenate(parts)
    values = values[np.isfinite(values)]
    if not values.size:
        return 0
    lo, hi = values.min(), values.max()
    n_out = int(sum(((d < lo) | (d > hi)).astype(int) for d in drawn).astype(bool).sum())
    if not n_out or hi <= lo:
        return 0
    pad = 0.08 * (hi - lo)
    ax.set_ylim(lo - pad, hi + pad)
    n_out = int(sum(((d < lo - pad) | (d > hi + pad)).astype(int)
                    for d in drawn).astype(bool).sum())
    if n_out:
        ax.text(0.995, 0.03, f"{n_out} cut by the axis: poorly constrained windows",
                transform=ax.transAxes, ha="right", va="bottom", fontsize=ANNOTATION_SIZE,
                color="0.35", bbox=dict(facecolor="w", edgecolor="none", alpha=0.8, pad=1))
    return n_out


def plot_window_quality(
    mr: "MovingRatio",
    which: str = "mswd",
    *,
    ax: "Axes | None" = None,
    time: str = "clock",
    t0: pd.Timestamp | None = None,
    color=None,
    linestyle: str = "-",
    label: str | None = None,
) -> tuple["Figure", "Axes"]:
    """
    A per-window diagnostic against time.

    Parameters
    ----------
    mr : MovingRatio
    which : {'mswd', 'x_span_snr'}
        MSWD (log axis, a line at 1: scatter as expected from the errors) or
        the plume span over the median x error (how much plume the window
        holds; a small value determines the slope poorly whatever its
        formal error).
    ax : Axes or None
        Draws on it; a new figure if ``None``.
    time, t0, color, linestyle, label
        As for :func:`plot_moving_ratio`.

    Returns
    -------
    (Figure, Axes)

    Raises
    ------
    PlumeIRError
        For an unknown ``which``.
    """
    if which not in _QUALITY_LABELS:
        raise PlumeIRError(f"which must be one of {tuple(_QUALITY_LABELS)}, got {which!r}")
    with style_context():
        fig, ax = axes_or_new(ax, SPECTRUM_SIZE)
        color = discrete_colors(1)[0] if color is None else color
        t = mr.table
        x, per_minute = time_values(pd.DatetimeIndex(t["time"]), time, t0)
        xb, vb = break_segments(x, t["segment"].to_numpy(), t[which].to_numpy(float))
        ax.plot(xb, vb, color=color, ls=linestyle, lw=0.9, label=label)
        if which == "mswd":
            ax.set_yscale("log")
            ax.axhline(1.0, color="k", ls=":", lw=0.6, zorder=1)
        else:
            ax.set_ylim(bottom=0)
        ax.set_ylabel(_QUALITY_LABELS[which])
        format_time_axis(ax, time, per_minute)
    return fig, ax


def plot_series_ratios(
    table: pd.DataFrame,
    *,
    ax: "Axes | None" = None,
    time: str = "clock",
    t0: pd.Timestamp | None = None,
    color=None,
    marker: str = "o",
    label: str | None = None,
    annotate_mswd: bool = True,
    by_order: bool = False,
    spread: pd.DataFrame | None = None,
    spread_label: str | None = None,
    pooled: pd.DataFrame | None = None,
    pooled_label: str | None = None,
) -> tuple["Figure", "Axes"]:
    """
    One ratio per series (or segment) against time.

    Each series is a point at the middle of its span, with a horizontal bar
    over the span and a vertical ±1σ bar.  With ``annotate_mswd`` and at
    most :data:`MAX_ANNOTATED_SERIES` series, each point carries its MSWD.
    With ``spread``, a wide light bar behind each point spans the series'
    moving-window slopes (lower to upper quantile) and a tick marks their
    median: how much the composition moved within the series, which the series'
    single line and its error do not show (decided with the developer,
    2026-11-16, in place of overlaying the series' moving-window curves).
    With ``pooled``, an open diamond beside each point gives the series'
    pooled (within-window) ratio ±1σ, the estimator robust to a background
    that drifts with the plume level.

    Parameters
    ----------
    table : pandas.DataFrame
        From :func:`~plumeIR.analysis.ratios.series_ratios` (``start``,
        ``stop``, ``slope``, ``slope_err``, ``mswd``; ``slope_err_jk``,
        when present and finite, is the error drawn: ``quoted_error``).
    time : {'clock', 'elapsed'}
    t0 : pandas.Timestamp or None
        Origin for ``'elapsed'``; the earliest start when ``None``.
    color, marker, label
        Style of the points.
    annotate_mswd : bool
    by_order : bool
        One position per series, labelled with its index (``table``'s), instead
        of a time axis: for series that overlap in time (the same spectra under
        two configs), which a time axis would draw on top of each other.
    spread : pandas.DataFrame or None
        From :func:`~plumeIR.analysis.ratios.window_spread`, with the same
        index as ``table`` (same ``by``).
    spread_label : str or None
        Legend label of the spread bars.
    pooled : pandas.DataFrame or None
        From :func:`~plumeIR.analysis.ratios.pooled_ratio`, indexed like
        ``table``.
    pooled_label : str or None
        Legend label of the pooled points.
    ax : Axes or None
        Draws on it; a new figure if ``None``.

    Returns
    -------
    (Figure, Axes)

    Raises
    ------
    PlumeIRError
        When ``spread`` or ``pooled`` is not indexed like ``table``.
    """
    with style_context():
        fig, ax = axes_or_new(ax, PANEL_SIZE)
        color = discrete_colors(1)[0] if color is None else color
        start = pd.DatetimeIndex(table["start"])
        stop = pd.DatetimeIndex(table["stop"])
        if t0 is None and len(start) and not start.isna().any():
            t0 = start.min()
        xs, per_minute = time_values(start, time, t0)
        xe, _ = time_values(stop, time, t0)
        if per_minute is None or by_order:      # one series per position
            xs = xe = np.arange(len(table), dtype=float)
        xc = 0.5 * (xs + xe)
        slope = table["slope"].to_numpy(float)
        if spread is not None:
            if not spread.index.equals(table.index):
                raise PlumeIRError("spread is not indexed like the series table: compute both "
                                   "with the same 'by' from the same table")
            ax.vlines(xc, spread["lower"].to_numpy(float), spread["upper"].to_numpy(float),
                      color=lighten(color, 0.6), lw=7, zorder=1, label=spread_label)
            ax.plot(xc, spread["median"].to_numpy(float), "_", ms=12, mew=1.2,
                    color=lighten(color, 0.2), zorder=2)
        ax.errorbar(xc, slope, yerr=quoted_error(table),
                    xerr=[xc - xs, xe - xc], fmt=marker, ms=4, color=color,
                    ecolor=lighten(color, 0.3), elinewidth=0.9, label=label, zorder=3)
        if pooled is not None:
            if not pooled.index.equals(table.index):
                raise PlumeIRError("pooled is not indexed like the series table: compute both "
                                   "with the same 'by' from the same table")
            ax.errorbar(xc, pooled["slope"].to_numpy(float),
                        yerr=quoted_error(pooled), fmt="D", ms=4, mfc="white",
                        mec=color, color=color, ecolor=lighten(color, 0.3), elinewidth=0.9,
                        zorder=3, label=pooled_label,
                        transform=offset_copy(ax.transData, fig=ax.figure, x=7, units="points"))
        if annotate_mswd and len(table) <= MAX_ANNOTATED_SERIES:
            for xi, yi, m in zip(xc, slope, table["mswd"].to_numpy(float)):
                if np.isfinite(yi) and np.isfinite(m):
                    ax.annotate(f"MSWD {m:.2g}", (xi, yi), xytext=(4, 4),
                                textcoords="offset points", fontsize=ANNOTATION_SIZE,
                                color=color)
        if by_order:
            ax.set_xticks(xc, [str(k) for k in table.index], rotation=20, ha="right",
                          fontsize=ANNOTATION_SIZE + 1)
            ax.set_xlim(-0.5, len(table) - 0.5)
            ax.set_xlabel("Series")
        else:
            format_time_axis(ax, time, per_minute)
    return fig, ax


def plot_window_scatter(
    comp: "CompositionTable",
    mr: "MovingRatio",
    at: int,
    *,
    ax: "Axes | None" = None,
    color=None,
    context: bool = True,
    colors: PointColors | None = None,
) -> tuple["Figure", "Axes"]:
    """
    The points of one window with its line, as fitted by ``mr``.

    The line is the one :func:`~plumeIR.analysis.ratios.moving_ratio` fitted
    for spectrum ``at`` (``mr.table`` row ``at``), not a refit, so it is the
    point the curve shows.

    Parameters
    ----------
    comp : CompositionTable
        The table ``mr`` was computed from.
    mr : MovingRatio
    at : int
        Position of the spectrum whose window is shown.
    color
        Colour of the window's points and line.
    context : bool
        Draw every other valid point of the table faintly behind.
    colors : PointColors or None
        Colour every point by a quantity instead (one value per spectrum of
        ``comp``); the window's points are then ringed.
    ax : Axes or None
        Draws on it; a new figure if ``None``.

    Returns
    -------
    (Figure, Axes)

    Raises
    ------
    PlumeIRError
        When ``mr`` does not belong to ``comp`` (different length).
    """
    if len(mr.table) != len(comp):
        raise PlumeIRError(f"the moving ratio has {len(mr.table)} rows, the table {len(comp)}: "
                           f"compute it from this table")
    with style_context():
        fig, ax = axes_or_new(ax, PANEL_SIZE)
        color = discrete_colors(1)[0] if color is None else color
        xv, sx = comp.column(mr.x, mr.excess, mr.mass)
        yv, sy = comp.column(mr.y, mr.excess, mr.mass)
        w = window_indices(comp, at, mr.width, unit=mr.unit, placement=mr.placement)
        ok = np.isfinite(xv) & np.isfinite(yv)
        if context:
            rest = ok.copy()
            rest[w] = False
            draw_faint(ax, xv[rest], yv[rest], rgba=None if colors is None else colors.rgba[rest],
                       label="rest of the table", keep_limits=False)
        wv = w[ok[w]]
        draw_points(ax, xv[wv], yv[wv], sx[wv], sy[wv], color=color,
                    label=f"window ({wv.size} spectra)")
        if colors is not None:
            # Ringed, so the window stands out of the coloured rest.
            ax.scatter(xv[wv], yv[wv], s=22, c=colors.rgba[wv], edgecolors="k", lw=0.5, zorder=2.5)
        row = mr.table.iloc[at]
        if np.isfinite(row["slope"]) and wv.size:
            draw_fit_line(ax, [np.nanmin(xv[wv]), np.nanmax(xv[wv])], row["slope"],
                          row["intercept"], label=f"ODR {row['slope']:.4g} ± {row['slope_err']:.2g}")
            ax.text(0.02, 0.97, f"MSWD {row['mswd']:.3g}\nintercept {row['intercept']:.3g}",
                    transform=ax.transAxes, va="top", fontsize=ANNOTATION_SIZE)
        suffix = " excess" if mr.excess else ""
        unit = "g m$^{-2}$" if mr.mass else "molec cm$^{-2}$"
        ax.set_xlabel(f"{pretty(mr.x)}{suffix} [{unit}]")
        ax.set_ylabel(f"{pretty(mr.y)}{suffix} [{unit}]")
    return fig, ax
