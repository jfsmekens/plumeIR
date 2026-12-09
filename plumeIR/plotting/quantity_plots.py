"""
Plots of any per-spectrum quantities of a finished series: one against
another, or stacked against time (``plumeIR plot``, and the final
``timeseries.png`` of a run).

The values come from ``plumeIR.quantities`` and are drawn as retrieved.
:func:`draw_scatter` and :func:`draw_series_panel` draw on an ``Axes`` they are
given; :func:`scatter_figure` and :func:`series_figure` lay out a whole figure,
on one they are given (a window's) or a plain off-screen ``Figure``.
"""

from __future__ import annotations

from collections.abc import Callable, Sequence
from dataclasses import dataclass, replace
from typing import TYPE_CHECKING

import numpy as np
from matplotlib.figure import Figure
from matplotlib.ticker import MaxNLocator

from plumeIR._style import ANNOTATION_SIZE, MARKERS, discrete_colors, lighten, style_context
from plumeIR.constants import PLOT_COLORS
from plumeIR.exceptions import PlumeIRError
from plumeIR.labels import COLUMN_UNITS, pretty
from plumeIR.plotting.coloring import NEUTRAL, PointColors, add_colorbar
from plumeIR.plotting.ratio_fit import RatioFit, fit_ratio
from plumeIR.plotting.time_axis import concise_dates
from plumeIR.quantities import Quantity, QuantityError, QuantityTable, spectrum_times
from plumeIR.units import molec_cm2_to_g_m2

if TYPE_CHECKING:
    from matplotlib.axes import Axes

#: Figure sizes [in]: a scatter, the width of the stacked panels, the height
#: of one, and of a strip (R², sun fraction).
SCATTER_SIZE = (6.4, 4.8)
SERIES_WIDTH, PANEL_HEIGHT, STRIP_HEIGHT = 10.0, 1.5, 0.9
#: A series panel spans these percentiles of its values widened by the margin
#: (a fraction of their span) each side, or all of them if they fit in that.
#: Values beyond are marked at the edge, so that one faulty fit does not
#: flatten the panel.
PANEL_PERCENTILES, PANEL_MARGIN = (1.0, 99.0), 0.3
_C_POINTS = "tab:blue"
_ESTIMATORS = {"odr": "York", "siegel": "Siegel", "theil": "Theil-Sen"}


@dataclass(frozen=True)
class PlotOptions:
    """
    How plots of a finished series look (the GUI's, too).

    Attributes
    ----------
    color_by : str or None
        Name of a quantity, ``'species'``, or ``None`` for one colour.
    color_range : (float, float) or None
        Ends of the colour scale.
    errors : bool or None
        Draw 1σ errors; ``None``: on a time series only.
    regression : str or None
        ``'odr'`` (York), ``'siegel'``, ``'theil'`` or ``'none'``; ``None``:
        York between two species, else none.
    overlay : bool
        A time series' quantities in one panel.
    utc : bool
        UTC time axis.
    """
    color_by:    str | None = None
    color_range: tuple[float, float] | None = None
    errors:      bool | None = None
    regression:  str | None = None
    overlay:     bool = False
    utc:         bool = False


# =============================================================================
# One quantity against another
# =============================================================================

def same_units(x: Quantity, y: Quantity) -> tuple[Quantity, Quantity]:
    """
    Two columns in one unit: a gas beside an aerosol in g m⁻², as every ratio
    with an aerosol.  Anything else is returned as it is.
    """
    def mass(q: Quantity) -> Quantity:
        if q.is_mass_column:
            return q
        return replace(q, values=molec_cm2_to_g_m2(q.values, q.species),
                       errors=molec_cm2_to_g_m2(q.errors, q.species), unit=COLUMN_UNITS[True])

    if x.species and y.species and (x.is_mass_column or y.is_mass_column):
        return mass(x), mass(y)
    return x, y


def fit_line(x: Quantity, y: Quantity, method: str | None = None,
             correlation: np.ndarray | float = 0.0) -> RatioFit | None:
    """
    The line through two quantities' points.

    Parameters
    ----------
    x, y : Quantity
    method : str or None
        As :attr:`PlotOptions.regression`.
    correlation : np.ndarray or float
        Of the two errors (York).

    Returns
    -------
    RatioFit or None
        ``None`` when not asked for, or with too few points.
    """
    if method is None:
        method = "odr" if x.species and y.species else "none"
    if method == "none" or x.name == y.name:
        return None
    return fit_ratio(x.values, y.values, x.errors, y.errors, method, correlation)


def _short(q: Quantity) -> str:
    return pretty(q.species) if q.species else q.label


def describe_fit(x: Quantity, y: Quantity, fit: RatioFit) -> str:
    """``'HCl/SO2 = 0.0376 ± 0.0007 (York, 418 spectra)'``."""
    err = f" ± {fit.slope_err:.2g}" if np.isfinite(fit.slope_err) else ""
    name = f"{_short(y)}/{_short(x)}" if x.species and y.species else "slope"
    how = _ESTIMATORS[fit.method]
    if fit.method == "odr" and not np.isfinite(fit.mswd):
        how += ", unweighted"
    return f"{name} = {fit.slope:.4g}{err} ({how}, {fit.n} spectra)"


def _points_color(q: Quantity, options: PlotOptions):
    if options.color_by == "species":
        return PLOT_COLORS.get(q.species, _C_POINTS)
    return _C_POINTS


def draw_scatter(ax: "Axes", x: Quantity, y: Quantity, fit: RatioFit | None = None,
                 colors: PointColors | None = None, color=_C_POINTS,
                 errors: bool = False):
    """
    One quantity against another, with a line through them.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
    x, y : Quantity
    fit : RatioFit or None
        Drawn across the points.
    colors : PointColors or None
        One per spectrum; else every point is ``color``.
    color
        Any Matplotlib colour.
    errors : bool
        1σ error bars.

    Returns
    -------
    matplotlib.collections.PathCollection
        The points.
    """
    if errors:
        ax.errorbar(x.values, y.values, xerr=x.errors, yerr=y.errors, fmt="none",
                    ecolor=NEUTRAL if colors is not None else lighten(color), elinewidth=0.5,
                    capsize=0, zorder=2)
    artist = ax.scatter(x.values, y.values, s=12, lw=0, zorder=2.5,
                        c=[color] if colors is None else colors.rgba)
    ok = np.isfinite(x.values) & np.isfinite(y.values)
    if fit is not None and ok.any():
        ends = np.array([x.values[ok].min(), x.values[ok].max()])
        limits = ax.get_ylim()              # the points', not a steep line's
        ax.plot(ends, fit.slope * ends + fit.intercept, "k--", lw=1.2, zorder=3)
        ax.set_ylim(limits)
    ax.set_xlabel(x.axis_label)
    ax.set_ylabel(y.axis_label)
    return artist


def scatter_figure(x: Quantity, y: Quantity, options: PlotOptions = PlotOptions(),
                   colors: PointColors | None = None, fit: RatioFit | None = None,
                   note: str = "", make_figure: Callable[..., Figure] = Figure
                   ) -> tuple[Figure, "Axes"]:
    """
    A figure of one quantity against another.

    Parameters
    ----------
    x, y : Quantity
        Times are not accepted: that is a series.
    options : PlotOptions
    colors : PointColors or None
    fit : RatioFit or None
    note : str
        Written under the plot.
    make_figure : callable
        ``Figure``, or ``pyplot.figure`` for a window.

    Raises
    ------
    PlumeIRError
        If no spectrum has both quantities.
    """
    for q in (x, y):
        if q.name == "time":
            raise PlumeIRError("time is not one side of a scatter: plot a series instead")
    n = int((np.isfinite(x.values) & np.isfinite(y.values)).sum())
    if n == 0:
        raise PlumeIRError(f"no spectrum selected has both {y.name} and {x.name}")
    with style_context():
        fig = make_figure(figsize=SCATTER_SIZE, layout="constrained")
        ax = fig.add_subplot()
        draw_scatter(ax, x, y, fit, colors, _points_color(y, options), bool(options.errors))
        if fit is not None:
            ax.set_title(describe_fit(x, y, fit), loc="left", fontsize=ANNOTATION_SIZE + 3)
        else:
            ax.set_title(f"{n} spectra", loc="left", fontsize=ANNOTATION_SIZE + 3)
        if colors is not None:
            add_colorbar(fig, ax, colors.norm, colors.label, colors.is_time,
                         extend=colors.extend)
        if note:
            fig.supxlabel(note, fontsize=ANNOTATION_SIZE, color="0.3")
    return fig, ax


# =============================================================================
# Against time
# =============================================================================

def default_series(quantities: QuantityTable, ids: Sequence[str]) -> list[str]:
    """
    The targets that vary (an aerosol's column alone), each window's R², and the sun fraction: those with
    values.
    """
    out = []
    targets = [n for n in quantities.targets if not n.startswith(("r0_", "wt_"))]
    for name in (*targets, "R2", "sun_fraction"):
        try:
            found = [q.values[np.isfinite(q.values)]
                     for q in quantities.resolve_all(name, ids)]
            # A single spectrum has no range, yet is worth showing.
            if any(v.size == 1 or (v.size and np.ptp(v) > 0) for v in found):
                out.append(name)
        except QuantityError:
            pass
    return out


def series_panels(quantities: QuantityTable, ids: Sequence[str], names: Sequence[str],
                  overlay: bool = False) -> list[list[Quantity]]:
    """
    The quantities of each panel of a time series: one panel per name, with
    one quantity per window where several have it, or all in one.

    Raises
    ------
    QuantityError
        For an unknown name, the time itself, or (``overlay``) different units.
    """
    panels = [quantities.resolve_all(n, ids) for n in names]
    if any(q.name == "time" for p in panels for q in p):
        raise QuantityError("time is the axis of a series, not one of its quantities")
    if overlay:
        panels = [[q for p in panels for q in p]]
        units = {q.unit for q in panels[0]}
        if len(units) > 1:
            raise QuantityError("--overlay needs quantities in one unit, not "
                                + ", ".join(q.axis_label for q in panels[0]))
    return panels


def panel_limits(values: np.ndarray) -> tuple[float, float] | None:
    """
    Limits of a series panel that leave outliers out, or ``None`` where every
    value fits (or none is finite).
    """
    v = values[np.isfinite(values)]
    if v.size == 0:
        return None
    lo, hi = np.percentile(v, PANEL_PERCENTILES)
    pad = PANEL_MARGIN * (hi - lo)
    if pad == 0 or (v.min() >= lo - pad and v.max() <= hi + pad):
        return None
    edge = 0.05 * (hi - lo)
    return max(lo - pad, v.min() - edge), min(hi + pad, v.max() + edge)


def draw_series_panel(ax: "Axes", t: np.ndarray, panel: Sequence[Quantity],
                      errors: bool = True, colors: PointColors | None = None) -> None:
    """
    Quantities against time: points, never joined, with 1σ error bars.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
    t : np.ndarray
        Times (``datetime64``) or numbers, in order.
    panel : sequence of Quantity
        Of one unit.
    errors : bool
    colors : PointColors or None
        One per spectrum, for every quantity of the panel.
    """
    fallback = discrete_colors(len(panel))
    known = [PLOT_COLORS.get(q.species) for q in panel]
    # Species' own colours, unless two quantities would share one.
    own = len(set(known)) == len(known) and None not in known
    limits = panel_limits(np.concatenate([q.values for q in panel]))
    for i, q in enumerate(panel):
        color = known[i] if own else fallback[i] if len(panel) > 1 else _C_POINTS
        marker = MARKERS[i % len(MARKERS)]
        if errors and q.errors is not None:
            ax.errorbar(t, q.values, yerr=q.errors, fmt="none", elinewidth=0.5, capsize=0,
                        ecolor="0.8" if colors is not None else lighten(color), zorder=1)
        if colors is None:
            ax.plot(t, q.values, ls="", marker=marker, ms=2.5, mec="none", color=color,
                    label=q.label, zorder=2)
        else:
            ax.scatter(t, q.values, s=8, lw=0, marker=marker, c=colors.rgba, label=q.label,
                       zorder=2)
        if limits is not None:
            for out, edge, mark in ((q.values > limits[1], 1.0, "^"),
                                    (q.values < limits[0], 0.0, "v")):
                if out.any():
                    ax.plot(t[out], np.full(out.sum(), edge), ls="", marker=mark, ms=4,
                            color=NEUTRAL if colors is not None else color, mec="none",
                            transform=ax.get_xaxis_transform(), clip_on=False, zorder=3)
    finite = np.concatenate([q.values[np.isfinite(q.values)] for q in panel])
    if limits is not None:
        ax.set_ylim(*limits)
        n_out = int(((finite < limits[0]) | (finite > limits[1])).sum())
        ax.annotate(f"{n_out} off scale", (1.0, 1.0), xycoords="axes fraction", xytext=(-3, 2),
                    textcoords="offset points", ha="right", va="bottom",
                    fontsize=ANNOTATION_SIZE, color="0.3")
    elif finite.size:
        # The values set the limits, not a poor fit's error.
        lo, hi = finite.min(), finite.max()
        pad = 0.05 * (hi - lo) or 0.05 * abs(hi) or 0.5
        ax.set_ylim(lo - pad, hi + pad)
    units = {q.unit for q in panel}
    unit = f"\n[{panel[0].unit}]" if len(units) == 1 and panel[0].unit else ""
    if len(panel) == 1:
        ax.set_ylabel(panel[0].label + unit)
    else:
        stems = {q.label.removesuffix(f" ({q.window})") for q in panel}
        ax.set_ylabel((stems.pop() if len(stems) == 1 else "") + unit)
        if len(panel) <= 12:
            leg = ax.legend(loc="center left", bbox_to_anchor=(1.0, 0.5), frameon=False,
                            handletextpad=0.1, borderaxespad=0.2)
            same = len({q.label.removesuffix(f" ({q.window})") for q in panel}) == 1
            if colors is not None:
                for handle in leg.legend_handles:
                    handle.set_color(NEUTRAL)
            for text, q in zip(leg.get_texts(), panel):
                if same and q.window:
                    text.set_text(q.window)


def _is_strip(panel: Sequence[Quantity]) -> bool:
    return all(q.is_fraction or q.name.endswith("R2") for q in panel)


def series_figure(quantities: QuantityTable, ids: Sequence[str],
                  names: Sequence[str] | None = None, options: PlotOptions = PlotOptions(),
                  keep: np.ndarray | None = None, colors: PointColors | None = None,
                  note: str = "", make_figure: Callable[..., Figure] = Figure
                  ) -> tuple[Figure, list["Axes"]]:
    """
    Quantities against time in stacked panels, one time axis.

    Parameters
    ----------
    quantities : QuantityTable
    ids : sequence of str
        Every spectrum of the series.
    names : sequence of str or None
        Panels; :func:`default_series` if empty.
    options : PlotOptions
    keep : np.ndarray of bool or None
        Spectra to draw.
    colors : PointColors or None
        One per spectrum *drawn*, in the order of ``ids``.
    note : str
        Written under the plot.
    make_figure : callable
        ``Figure``, or ``pyplot.figure`` for a window.

    Raises
    ------
    QuantityError
        As :func:`series_panels`, or for UTC that is not known.
    PlumeIRError
        If no quantity has a value.
    """
    ids = list(ids)
    if options.utc:
        t = quantities.utc_times(ids)
        if t is None:
            raise QuantityError("the series' times are not known in UTC (*DATA utc_offset)")
    else:
        t = spectrum_times(ids)
    dates = t is not None
    if t is None:
        t = np.arange(1.0, len(ids) + 1)
    kept = np.flatnonzero(np.ones(len(ids), bool) if keep is None else keep)
    by_time = np.argsort(t[kept], kind="stable")
    kept = kept[by_time]
    if colors is not None:
        colors = replace(colors, values=colors.values[by_time])

    panels = series_panels(quantities, [ids[i] for i in kept],
                           names or default_series(quantities, ids), options.overlay)
    panels = [p for p in ([q for q in p if q.has_values] for p in panels) if p]
    if not panels:
        raise PlumeIRError("no spectrum selected has a value to plot")
    heights = ([4.2] if options.overlay else
               [STRIP_HEIGHT if _is_strip(p) else PANEL_HEIGHT for p in panels])
    if len(panels) == 1:
        heights = [4.2]
    with style_context():
        fig = make_figure(figsize=(SERIES_WIDTH, sum(heights) + 0.6), layout="constrained")
        axes = fig.subplots(len(panels), 1, sharex=True, squeeze=False,
                            gridspec_kw={"height_ratios": heights})[:, 0]
        for ax, panel in zip(axes, panels):
            draw_series_panel(ax, t[kept], panel, options.errors is not False, colors)
            if not _is_strip(panel):
                ax.yaxis.set_major_locator(MaxNLocator(nbins=4, min_n_ticks=3))
        fig.align_ylabels(list(axes))
        if dates:
            concise_dates(axes[-1].xaxis)
            axes[-1].set_xlabel("Time (UTC)" if options.utc else "Time (instrument clock)")
        else:
            axes[-1].set_xlabel("Spectrum number")
        if colors is not None:
            add_colorbar(fig, list(axes), colors.norm, colors.label, colors.is_time,
                         extend=colors.extend)
        if note:
            fig.supxlabel(note, fontsize=ANNOTATION_SIZE, color="0.3")
    return fig, list(axes)
