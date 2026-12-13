"""
Quantities against time: one drawing for every time series (developer,
2026-12-11).

    plot_series         stacked panels, one per quantity in its own units
    draw_series_panel   one such panel, on Axes it is given
    ScaledSeriesPlot    every quantity on one axis, each scaled to its range,
                        joined (the run canvas: do the gases move together?)

A panel draws its points as every scatter does (``plotting/scatter.py``),
with 1σ bars and values beyond the panel's limits marked at its edge, joined
by a faint line that breaks wherever consecutive points were not acquired
one after the other (``plumeIR/segments.py``; ``join=False`` leaves the
points alone).  ``plot_series(..., scaled=True)`` gives the one-axis form; a layout
that redraws it holds a :class:`ScaledSeriesPlot` and calls ``update``.

Replaces ``TimeSeriesPanel``'s drawing (now ``ScaledSeriesPlot``),
``quantity_plots.series_figure`` and ``draw_series_panel`` (moved here),
``preprocess.plot_preprocess_series`` (a thin line until 2026-12-11) and the overview's
reference column (``AnalysisView._draw_series``).
"""

from __future__ import annotations

from collections.abc import Sequence
from dataclasses import replace
from typing import TYPE_CHECKING

import numpy as np
from matplotlib.colors import to_rgb
from matplotlib.ticker import MaxNLocator

from plumeIR.constants import PLOT_COLORS
from plumeIR.exceptions import PlumeIRError
from plumeIR.labels import pretty
from plumeIR.plotting.coloring import NEUTRAL, PointColors, add_colorbar
from plumeIR.plotting.ratio import quantity_unit, target_name
from plumeIR.plotting.scatter import FAINT_ALPHA, POINT_COLOR, POINT_SIZE, draw_points
from plumeIR.plotting.style import (
    ANNOTATION_SIZE, MARKERS, discrete_colors, lighten, new_figure, style_context,
)
from plumeIR.plotting.time_axis import concise_dates
from plumeIR.quantities import Quantity, QuantityError, QuantityTable, spectrum_times
from plumeIR.segments import acquisition_pauses, line_breaks

if TYPE_CHECKING:
    from matplotlib.axes import Axes
    from matplotlib.figure import Figure

    from plumeIR.series.results import SeriesResults

#: Figure sizes [in]: the width of the stacked panels, the height of one, of
#: a strip (R², sun fraction), and of a figure with one panel.
SERIES_WIDTH, PANEL_HEIGHT, STRIP_HEIGHT, SINGLE_HEIGHT = 10.0, 1.5, 0.9, 4.2
#: A series panel spans these percentiles of its values widened by the margin
#: (a fraction of their span) each side, or all of them if they fit in that.
#: Values beyond are marked at the edge, so that one faulty fit does not
#: flatten the panel.
PANEL_PERCENTILES, PANEL_MARGIN = (1.0, 99.0), 0.3
#: The cursor of a selected spectrum: the ratio plots' highlight red.
CURSOR_COLOR = "tab:red"
#: The line joining a panel's points (``join``, on by default; developer,
#: 2026-12-11, chosen from five drawn line styles): the points'
#: colour lightened by this fraction, opaque so that it does not darken where
#: it doubles back; neutral grey under points coloured by a quantity.
JOIN_LIGHTEN, JOIN_WIDTH, JOIN_GREY = 0.55, 0.6, "0.6"


# =============================================================================
# One panel
# =============================================================================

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


def is_strip(panel: Sequence[Quantity]) -> bool:
    """A panel of fractions or R²: drawn lower than the others."""
    return all(q.is_fraction or q.name.endswith("R2") for q in panel)


def draw_series_panel(ax: "Axes", t: np.ndarray, panel: Sequence[Quantity],
                      errors: bool = True, colors: PointColors | None = None,
                      join: bool = True, breaks: np.ndarray | None = None) -> None:
    """
    Quantities against time: points with 1σ error bars, joined by a faint
    line.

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
    join : bool
        A faint line joining consecutive points.  It never joins across a
        break, nor across a missing value (a failed fit).
    breaks : np.ndarray of int or None
        Indices of the points that start a new stretch of line
        (:func:`plumeIR.segments.line_breaks`, which :func:`plot_series`
        passes); if ``None``, the pauses between the times ``t`` alone.
    """
    if join:
        cut = (np.flatnonzero(acquisition_pauses(t)) + 1 if breaks is None
               else np.asarray(breaks, dtype=int))
        t_line = np.insert(t, cut, t[cut])
    fallback = discrete_colors(len(panel))
    known = [PLOT_COLORS.get(q.species) for q in panel]
    # Species' own colours, unless two quantities would share one.
    own = len(set(known)) == len(known) and None not in known
    limits = panel_limits(np.concatenate([q.values for q in panel]))
    for i, q in enumerate(panel):
        color = known[i] if own else fallback[i] if len(panel) > 1 else POINT_COLOR
        if join:
            ax.plot(t_line, np.insert(np.asarray(q.values, float), cut, np.nan),
                    color=JOIN_GREY if colors is not None else lighten(color, JOIN_LIGHTEN),
                    lw=JOIN_WIDTH, zorder=1.5)
        draw_points(ax, t, q.values, sy=q.errors if errors else None,
                    color=NEUTRAL if colors is not None else color,
                    rgba=None if colors is None else colors.rgba,
                    marker=MARKERS[i % len(MARKERS)], label=q.label)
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


# =============================================================================
# Scaled to their ranges, on one axis
# =============================================================================

class ScaledSeriesPlot:
    """
    Quantities against time on one axis, each scaled to its own range, joined
    within a segment (not across acquisition gaps).

    Columns of different species differ by orders of magnitude and in units,
    so each is scaled ``(y − min) / (max − min)`` over the spectra shown, 0
    at its minimum and 1 at its maximum; the legend, above the axes so it
    never covers the data, gives both.  Changed 2026-11-18 (developer) from
    v2's ``y / max``, which squashed a series with a large background (H2O,
    CO2: a few percent of variation near 1) against the top of the axes.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
    names : sequence of str or None
        Targets or other quantities; the results' targets if ``None`` (set on
        the first update).
    """

    def __init__(self, ax: "Axes", names: Sequence[str] | None = None) -> None:
        self.ax = ax
        self.names = list(names) if names is not None else None
        self._lines: dict = {}
        self._hidden: dict = {}     # points of spectra set aside
        self._dates = False
        self._styled = False
        self._cursor = None
        ax.set_ylabel("Column, scaled to its range")
        ax.set_xlabel("Time")
        if self.names is not None:
            self._make_lines()

    def _make_lines(self) -> None:
        # Each species keeps its own colour on every plot (constants.PLOT_COLORS,
        # chosen 2026-11-10); Dark2 by position only for a species without one,
        # the next one unlike those of the species here (SO2's is almost a
        # Dark2 colour).
        taken = [np.array(to_rgb(PLOT_COLORS[sp])) for sp in self.names if sp in PLOT_COLORS]
        free = iter([c for c in discrete_colors(max(len(self.names), 8))
                     if all(np.linalg.norm(np.array(c) - o) > 0.2 for o in taken)]
                    + discrete_colors(len(self.names)))
        for i, sp in enumerate(self.names):
            color = PLOT_COLORS[sp] if sp in PLOT_COLORS else next(free)
            (line,) = self.ax.plot([], [], color=color, ls="-",
                                   marker=MARKERS[i % len(MARKERS)], ms=POINT_SIZE, lw=0.9,
                                   label=pretty(sp))
            self._lines[sp] = line

    @property
    def lines(self) -> dict:
        """The line of each quantity, by name."""
        return self._lines

    def update(self, results: "SeriesResults", *, names: Sequence[str] | None = None,
               last: int | None = None, keep: np.ndarray | None = None,
               cursor: int | None = None) -> None:
        """
        Redraw from the results.

        Parameters
        ----------
        results : SeriesResults
        names : sequence of str or None
            The quantities, where none were given at construction; the
            results' targets if ``None`` too.  Used on the first update only.
        last : int or None
            Only the latest ``last`` spectra (a live scroll window).
        keep : np.ndarray of bool or None
            Spectra drawn, over every received one; the rest faint.
        cursor : int or None
            Index of a spectrum to mark with a vertical line.
        """
        if self.names is None:
            self.names = list(results.targets if names is None else names)
            self._make_lines()
        if not self._styled:
            # Aerosols dashed with open markers, gases solid and filled, so a
            # particle reads as one without its colour.
            for sp, line in self._lines.items():
                if results.is_aerosol(sp):
                    line.set_linestyle("--")
                    line.set_markerfacecolor("white")
            if not all(map(results.is_column, self._lines)):
                self.ax.set_ylabel("Scaled to its range")
            self._styled = True
        if results.n_received == 0:
            return
        t = results.times(last)
        is_time = np.issubdtype(t.dtype, np.datetime64)
        drawn = results.spectrum_ids
        drawn = drawn if last is None else drawn[-last:]
        kept = np.ones(len(t), dtype=bool) if keep is None else np.asarray(keep)[-len(t):]
        # A point without a value breaks the lines at each pause and wherever
        # acquired spectra are missing between two received (skipped before
        # fitting, or not yet arrived in a parallel run).
        gaps = line_breaks(drawn, results.acquired_ids, spectrum_times)
        t_line = np.insert(t, gaps, t[gaps])
        for sp, line in self._lines.items():
            y, _ = results.column(sp, last)
            finite = np.isfinite(y) & kept
            lo = np.min(y[finite]) if finite.any() else np.nan
            hi = np.max(y[finite]) if finite.any() else np.nan
            span = hi - lo
            # A constant series (or a single spectrum) has no range: drawn at
            # mid-height rather than dropped, so it stays visible.
            scaled = ((y - lo) / span if np.isfinite(span) and span > 0
                      else np.where(finite, 0.5, np.nan))
            line.set_data(t_line, np.insert(np.where(kept, scaled, np.nan), gaps, np.nan))
            # Spectra set aside: those within the range of the ones shown.
            faint = ~kept & (scaled >= 0) & (scaled <= 1)
            if sp not in self._hidden and faint.any():
                (self._hidden[sp],) = self.ax.plot(
                    [], [], color=line.get_color(), ls="", marker=line.get_marker(),
                    ms=POINT_SIZE, mec="none", alpha=FAINT_ALPHA)
            if sp in self._hidden:
                self._hidden[sp].set_data(t[faint], scaled[faint])
            unit = quantity_unit(results, sp)
            line.set_label(f"{target_name(results, sp)}, {_fmt(lo)} to {_fmt(hi)} {unit}".rstrip())
        if cursor is not None:
            self._draw_cursor(results.times()[cursor])
        if is_time and not self._dates:
            concise_dates(self.ax.xaxis)
            self.ax.set_xlabel("Time")
            self._dates = True
        elif not is_time:
            self.ax.set_xlabel("Spectrum number")
        self.ax.relim()
        self.ax.autoscale_view()
        # A legend only for two or more series; one series is named in the title.
        if len(self._lines) >= 2:
            self.ax.legend(loc="lower left", bbox_to_anchor=(0.0, 1.0),
                           ncol=min(len(self._lines), 4), frameon=False,
                           borderaxespad=0.2, fontsize=ANNOTATION_SIZE + 1)
        elif self._lines:
            (line,) = self._lines.values()
            self.ax.set_title(line.get_label(), loc="left", fontsize=ANNOTATION_SIZE + 1)

    def _draw_cursor(self, at) -> None:
        if self._cursor is None:
            # Red dashes above the series, as the selected point's red circle
            # on the ratio plots (developer, 2026-11-18).
            self._cursor = self.ax.axvline(at, color=CURSOR_COLOR, ls="--", lw=1.5, zorder=3)
            # A dot on each frame edge.  Axes-fraction y, so the dots stay on
            # the edges whatever the limits, never enter relim, and, unclipped,
            # sit across the frame instead of being cut in half.
            (self._cursor_ends,) = self.ax.plot(
                [at, at], [0.0, 1.0], ls="", marker="o", ms=5, mfc=CURSOR_COLOR, mec="k",
                mew=0.5, zorder=4, transform=self.ax.get_xaxis_transform(), clip_on=False)
        self._cursor.set_xdata([at, at])
        self._cursor_ends.set_xdata([at, at])


def _fmt(v: float, digits: int = 3) -> str:
    """Compact number for a legend; ``n/a`` for NaN."""
    return "n/a" if not np.isfinite(v) else f"{v:.{digits}g}"


# =============================================================================
# The function
# =============================================================================

def default_series(quantities: QuantityTable, ids: Sequence[str]) -> list[str]:
    """
    The targets that vary (an aerosol's column alone), each window's R², and
    the sun fraction: those with values.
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


def _source(source, ids) -> tuple[QuantityTable, list[str]]:
    if isinstance(source, QuantityTable):
        if ids is None:
            raise PlumeIRError("plot_series on a QuantityTable needs ids, its spectra")
        return source, list(ids)
    return source.quantities, list(source.spectrum_ids if ids is None else ids)


def plot_series(source, names: Sequence[str] | None = None, axes=None, *,
                fig: "Figure | None" = None, ids: Sequence[str] | None = None,
                keep: np.ndarray | None = None, colors: PointColors | None = None,
                errors: bool = True, overlay: bool = False, utc: bool = False,
                scaled: bool = False, join: bool = True,
                acquired: Sequence[str] | None = None,
                note: str = "") -> tuple["Figure", list["Axes"]]:
    """
    Quantities against time, one panel each in its own units, sharing a time
    axis; or (``scaled``) all on one axis, each scaled to its range.

    Parameters
    ----------
    source : SeriesResults or QuantityTable
        A series' results; or its quantities, with ``ids``.
    names : sequence of str or None
        Quantities (``plumeIR plot list``); :func:`default_series` if empty.
    axes : Axes or sequence of Axes or None
        One per panel (one for ``scaled`` or ``overlay``); a new figure if
        ``None``.
    fig : Figure or None
        Lay the panels out in this figure instead of a new one (a window's).
    ids : sequence of str or None
        Every spectrum of the series, in order; the results' if ``None``.
    keep : np.ndarray of bool or None
        Spectra to draw, one per id.
    colors : PointColors or None
        One per spectrum *drawn*, in the order of ``ids``.
    errors : bool
        1σ error bars.
    overlay : bool
        Every quantity in one panel (one unit).
    utc : bool
        UTC time axis (``*DATA utc_offset``).
    scaled : bool
        The one-axis form of :class:`ScaledSeriesPlot` (needs ``SeriesResults``).
    join : bool
        A faint line joining consecutive spectra (on by default since
        2026-12-11, developer); it breaks at pauses in the
        acquisition and wherever a spectrum acquired between two drawn is
        not drawn: skipped before fitting, or dropped by ``keep``
        (developer, 2026-12-11; :mod:`plumeIR.segments`).
    acquired : sequence of str or None
        Every spectrum the series acquired, including those skipped before
        fitting; the results' ``acquired_ids`` if ``source`` is
        ``SeriesResults``, else ``ids``.
    note : str
        Written under the plot.

    Returns
    -------
    (Figure, list of Axes)

    Raises
    ------
    QuantityError
        For an unknown name, the time, units that differ under ``overlay``,
        or UTC that is not known.
    PlumeIRError
        If no quantity has a value, or ``axes`` do not match the panels.
    """
    if scaled:
        return _plot_scaled(source, names, axes, fig=fig, keep=keep)
    quantities, ids = _source(source, ids)
    if acquired is None and not isinstance(source, QuantityTable):
        acquired = source.acquired_ids
    if utc:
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
    breaks = line_breaks([ids[i] for i in kept], ids if acquired is None else acquired,
                         spectrum_times)
    if colors is not None:
        colors = replace(colors, values=colors.values[by_time])

    panels = series_panels(quantities, [ids[i] for i in kept],
                           names or default_series(quantities, ids), overlay)
    panels = [p for p in ([q for q in p if q.has_values] for p in panels) if p]
    if not panels:
        raise PlumeIRError("no spectrum selected has a value to plot")
    with style_context():
        fig, axes = _panel_axes(axes, fig, panels, overlay)
        for ax, panel in zip(axes, panels):
            draw_series_panel(ax, t[kept], panel, errors, colors, join, breaks)
            if not is_strip(panel):
                ax.yaxis.set_major_locator(MaxNLocator(nbins=4, min_n_ticks=3))
        fig.align_ylabels(list(axes))
        if dates:
            concise_dates(axes[-1].xaxis)
            axes[-1].set_xlabel("Time (UTC)" if utc else "Time (instrument clock)")
        else:
            axes[-1].set_xlabel("Spectrum number")
        if colors is not None:
            add_colorbar(fig, list(axes), colors.norm, colors.label, colors.is_time,
                         extend=colors.extend)
        if note:
            fig.supxlabel(note, fontsize=ANNOTATION_SIZE, color="0.3")
    return fig, list(axes)


def _panel_axes(axes, fig, panels, overlay) -> tuple["Figure", list["Axes"]]:
    """The given axes (checked), or the panels laid out in ``fig`` or a new figure."""
    if axes is not None:
        axes = list(np.atleast_1d(axes))
        if len(axes) != len(panels):
            raise PlumeIRError(f"{len(panels)} panels to draw, {len(axes)} axes given")
        return axes[0].figure, axes
    heights = ([SINGLE_HEIGHT] if overlay or len(panels) == 1 else
               [STRIP_HEIGHT if is_strip(p) else PANEL_HEIGHT for p in panels])
    size = (SERIES_WIDTH, sum(heights) + 0.6)
    if fig is None:
        fig = new_figure(figsize=size)
    else:
        fig.set_size_inches(*size)
        fig.set_layout_engine("constrained")
    axes = fig.subplots(len(panels), 1, sharex=True, squeeze=False,
                        gridspec_kw={"height_ratios": heights})[:, 0]
    return fig, list(axes)


def _plot_scaled(results, names, axes, *, fig, keep) -> tuple["Figure", list["Axes"]]:
    if isinstance(results, QuantityTable):
        raise PlumeIRError("plot_series(scaled=True) needs SeriesResults, not a QuantityTable")
    with style_context():
        if axes is not None:
            ax = np.atleast_1d(axes)[0]
            fig = ax.figure
        else:
            if fig is None:
                fig = new_figure(figsize=(SERIES_WIDTH, SINGLE_HEIGHT))
            ax = fig.add_subplot()
        ScaledSeriesPlot(ax, names).update(results, keep=keep)
    return fig, [ax]
