"""
Figures of Xgas and ΔX of a solar series (:mod:`plumeIR.analysis.xgas`).

Plot functions follow the plot contract (:mod:`plumeIR.plotting`): library data in, ``ax=None`` draws a new figure, ``(fig, ax)`` returned,
no pyplot.  :func:`xgas_figures` builds the standard set with them.

- :func:`plot_plume_reference`: the reference gas (SO2) slant column against
  time, out-of-plume spectra marked, the detection threshold not drawn (it
  is per spectrum).
- :func:`plot_xgas`: one gas's Xgas against time, one marker per window (in
  the saved figure one panel per window, on one scale per gas);
  spectra with too little of the sun visible hollow and excluded from
  everything else; the background in time with its ±1σ band.  The y range
  is set by the filled points: hollow ones far outside it (a partly covered
  sun lowers every column) are clipped, and counted.
- :func:`plot_delta_x`: ΔX against the reference gas.

**Colour** (``color_by``): ``gas``, the species' own colour
(``constants.PLOT_COLORS``, as on every other figure; the default);
``window``, a discrete colour per window; or a quantity on a sequential map
with a colour bar, by name (``plumeIR.quantities``), of which three are this
analysis's own: ``time`` (UTC, as the axis), ``sun_fraction`` (of each
window's range) and ``plume`` (the reference gas's slant column).  Colour is
never the only carrier: windows differ in marker, and the sun-fraction cut
is filled against hollow.
"""

from __future__ import annotations

import logging
from dataclasses import replace
from typing import TYPE_CHECKING

import matplotlib.dates as mdates
import numpy as np
from matplotlib.figure import Figure

from plumeIR.plotting.style import (
    ANNOTATION_SIZE, MARKERS, PANEL_SIZE, SPECTRUM_SIZE, axes_or_new, discrete_colors, lighten,
    style_context,
)
from plumeIR.constants import gas_color
from plumeIR.labels import COLUMN_UNITS, pretty
from plumeIR.plotting.coloring import PointColors, add_colorbar, point_colors
from plumeIR.plotting.time_axis import concise_dates, format_time_axis, time_values
from plumeIR.quantities import Quantity, QuantityError, QuantityTable

if TYPE_CHECKING:
    from matplotlib.axes import Axes

    from plumeIR.analysis.xgas import XgasTrace, XgasTable

logger = logging.getLogger(__name__)

#: Gases whose median Xgas is below this [ppm] are drawn in ppb.
PPB_BELOW = 10.0
_MARKER_SIZE = 9.0
_BAND_ALPHA = 0.35
#: Margin around the quoted (filled) points, as a fraction of their range.
_Y_MARGIN = 0.15
#: ``color_by`` choices with one colour per trace; any other is a quantity.
FIXED_COLORS: tuple[str, ...] = ("gas", "window")
#: Background line and band when the points are coloured by a quantity.
_NEUTRAL = "0.25"


class _Coloring:
    """
    How points are coloured: a fixed colour per (gas, window), or one value
    per spectrum on a shared map and norm (so every panel and the colour bar
    agree).

    Raises
    ------
    PlumeIRError
        For a ``color_by`` that is neither (``QuantityError``).
    """

    def __init__(self, xt: "XgasTable", color_by: str, windows: list[str],
                 quantities: QuantityTable | None = None):
        self.mode = color_by.lower()
        self.window_colors = dict(zip(windows, discrete_colors(len(windows))))
        self.colors: PointColors | None = None      # by a quantity
        self.by_window: dict | None = None          # values that differ between windows
        if self.mode in FIXED_COLORS:
            return
        if self.mode in ("visible", "sun_fraction"):
            # Per trace: each window takes its own range's fraction.
            self.by_window = {s.window: np.asarray(s.visible, dtype=float) for s in xt.traces}
            ranges = ", ".join(sorted({s.visible_range.upper() for s in xt.traces}))
            q = Quantity("sun_fraction", np.concatenate(list(self.by_window.values())
                                                        or [np.full(1, np.nan)]),
                         label=f"Sun fraction ({ranges})")
        elif self.mode == "time":
            # As the time axis: UTC where known.
            utc = len(xt.time_utc) and not xt.time_utc.isna().any()
            t = xt.time_utc.tz_convert(None) if utc else xt.time
            q = Quantity("time", np.arange(1.0, len(t) + 1) if t.isna().any() else t.to_numpy(),
                         label="Time [UTC]" if utc else "Time")
        elif self.mode == "plume":
            # The reference gas of this analysis, as the other panels.
            q = Quantity("plume", np.asarray(xt.plume, dtype=float),
                         label=f"{pretty(xt.reference)} slant" if xt.reference else "",
                         unit=COLUMN_UNITS[False])
        else:
            try:
                q = (quantities or QuantityTable()).resolve(color_by, xt.spectrum_id)
            except QuantityError as exc:
                raise QuantityError(f"color_by: {exc}; or {', '.join(FIXED_COLORS)}") from exc
        self.colors = point_colors(q)
        if self.colors is None:
            logger.warning("Xgas colours: the series has no values for %r; drawn in each "
                           "gas's colour", color_by)

    @property
    def continuous(self) -> bool:
        return self.colors is not None

    def fixed(self, gas: str, window: str):
        """The colour of a trace when not continuous; neutral otherwise."""
        if self.continuous:
            return _NEUTRAL
        if self.mode == "window":
            return self.window_colors[window]
        return gas_color(gas)

    def point_kwargs(self, gas: str, window: str, sel: np.ndarray, hollow: bool) -> dict:
        """``scatter`` keywords for the points ``sel`` of one trace."""
        if self.continuous:
            c = self.colors
            if self.by_window:
                c = replace(c, values=self.by_window.get(window, np.full(len(sel), np.nan)))
            rgba = c.rgba[sel]
            return ({"facecolors": "none", "edgecolors": rgba, "lw": 0.6} if hollow
                    else {"c": rgba, "lw": 0})
        c = self.fixed(gas, window)
        return ({"facecolors": "none", "edgecolors": c, "lw": 0.6} if hollow
                else {"color": c, "lw": 0})

    def colorbar(self, fig: Figure, axes) -> None:
        """A colour bar for a continuous colouring (nothing otherwise)."""
        if not self.continuous:
            return
        c = self.colors
        add_colorbar(fig, axes, c.norm, c.label, c.is_time, shrink=0.5, extend=c.extend)


def check_color_by(color_by: str, quantities: QuantityTable | None) -> str:
    """
    ``color_by`` if this series has it, else ``'gas'`` with a warning: the
    series of a comparison need not all have it.
    """
    if color_by.lower() in (*FIXED_COLORS, "time", "visible", "sun_fraction", "plume"):
        return color_by
    try:
        (quantities or QuantityTable()).resolve(color_by, ())
    except QuantityError as exc:
        logger.warning("Xgas colours: %s", exc)
        return FIXED_COLORS[0]
    return color_by


def xgas_unit(values: np.ndarray) -> tuple[float, str]:
    """``(scale, unit)`` from ppm: ppb below :data:`PPB_BELOW` ppm, else ppm."""
    med = np.nanmedian(values) if np.isfinite(values).any() else np.nan
    return (1e3, "ppb") if med < PPB_BELOW else (1.0, "ppm")


def _times(xt: "XgasTable") -> tuple[np.ndarray, str]:
    """Plot coordinates: UTC when every spectrum has it, else the instrument clock."""
    if len(xt.time_utc) and not xt.time_utc.isna().any():
        return mdates.date2num(xt.time_utc.tz_convert(None).to_numpy()), "utc"
    x, per_minute = time_values(xt.time, "clock")
    return x, "clock" if per_minute is not None else "position"


def _format_time(ax: "Axes", kind: str) -> None:
    if kind == "utc":
        concise_dates(ax.xaxis)
        ax.set_xlabel("Time [UTC]")
    else:
        format_time_axis(ax, "clock", 1.0 if kind == "clock" else None)


def plot_plume_reference(
    xt: "XgasTable",
    *,
    ax: "Axes | None" = None,
    color="0.25",
) -> tuple["Figure", "Axes"]:
    """
    The reference gas's slant column against time; out-of-plume spectra as
    open squares.

    Parameters
    ----------
    ax : Axes or None
        Draws on it; a new figure if ``None``.

    Returns
    -------
    (Figure, Axes)
    """
    with style_context():
        fig, ax = axes_or_new(ax, SPECTRUM_SIZE)
        if xt.reference is None:
            ax.text(0.5, 0.5, "no plume reference gas", transform=ax.transAxes,
                    ha="center", va="center", fontsize=ANNOTATION_SIZE + 1)
            return fig, ax
        t, kind = _times(xt)
        y = xt.plume
        ax.errorbar(t, y, yerr=xt.plume_err, fmt="o", ms=2.5, color=color,
                    ecolor=lighten(color), elinewidth=0.5, lw=0,
                    label=f"{pretty(xt.reference)}")
        if xt.out_of_plume.any():
            o = xt.out_of_plume
            ax.scatter(t[o], y[o], s=30, marker="s", facecolors="none",
                       edgecolors="k", lw=0.8, zorder=3,
                       label=f"out of plume (< {xt.settings.plume_sigma:g}σ)")
        ax.set_ylabel(f"{pretty(xt.reference)} slant [molec cm$^{{-2}}$]")
        _format_time(ax, kind)
        return fig, ax


def plot_xgas(xt: "XgasTable", gas: str, *, ax: "Axes | None" = None, color_by: str = "gas",
              markers: dict | None = None, coloring: "_Coloring | None" = None,
              window: str | None = None) -> tuple["Figure", "Axes"]:
    """
    Xgas of ``gas`` against time, every window that fits it.

    Parameters
    ----------
    xt : XgasTable
    gas : str
    color_by : str
        See the module docstring.
    markers : dict or None
        Per window; the house markers by default.
    coloring : _Coloring or None
        Shared between panels by :func:`xgas_figures`, so their colour
        scales agree; built from ``color_by`` when ``None``.  A continuous
        colouring draws no colour bar here: add one with
        ``coloring.colorbar(fig, axes)``.
    window : str or None
        Draw this window only, on the scale of them all.
    ax : Axes or None
        Draws on it; a new figure if ``None``.

    Returns
    -------
    (Figure, Axes)
    """
    with style_context():
        fig, ax = axes_or_new(ax, SPECTRUM_SIZE)
        traces = [s for s in xt.traces if s.gas == gas]
        windows = [s.window for s in traces]
        coloring = coloring or _Coloring(xt, color_by, windows)
        markers = markers or {w: MARKERS[i % len(MARKERS)] for i, w in enumerate(windows)}
        t, kind = _times(xt)
        scale, unit = xgas_unit(np.concatenate([s.values()[0] for s in traces]))
        drawn = [s for s in traces if window in (None, s.window)]
        for s in drawn:
            dim = s.visible < xt.settings.min_visible
            c, m = coloring.fixed(gas, s.window), markers[s.window]
            good = s.valid
            lab = s.window + (" (target)" if s.target else "")
            ax.scatter(t[good], s.xgas[good] * scale, s=_MARKER_SIZE, marker=m,
                       label=lab, **coloring.point_kwargs(gas, s.window, good, False))
            if dim.any():
                ax.scatter(t[dim], s.xgas[dim] * scale, s=_MARKER_SIZE, marker=m,
                           **coloring.point_kwargs(gas, s.window, dim, True))
            if s.has_background:
                b, be = s.background * scale, s.background_err * scale
                for k in np.unique(xt.segment):
                    here = (xt.segment == k) & np.isfinite(b)
                    if here.any():
                        ax.fill_between(t[here], (b - be)[here], (b + be)[here],
                                        color=lighten(c), alpha=_BAND_ALPHA, lw=0)
                        ax.plot(t[here], b[here], color=c, lw=1.2)
        shown = np.concatenate([s.xgas[s.valid] for s in traces]) * scale
        shown = shown[np.isfinite(shown)]
        if shown.size:
            lo, hi = shown.min(), shown.max()
            pad = _Y_MARGIN * (hi - lo) if hi > lo else 0.01 * abs(hi) or 1.0
            ax.set_ylim(lo - pad, hi + pad)
            every = np.concatenate([s.xgas[s.visible < xt.settings.min_visible]
                                    for s in drawn] or [np.empty(0)]) * scale
            clipped = int(np.sum((every < lo - pad) | (every > hi + pad)))
            if clipped:
                ax.text(0.995, 0.03, f"{clipped} hollow points outside", transform=ax.transAxes,
                        ha="right", va="bottom", fontsize=ANNOTATION_SIZE)
        ax.set_ylabel(f"X{pretty(gas)} [{unit}]")
        _format_time(ax, kind)
        return fig, ax


def plot_delta_x(
    xt: "XgasTable",
    trace: "XgasTrace",
    *,
    ax: "Axes | None" = None,
    color_by: str = "gas",
    marker: str = "o",
    coloring: "_Coloring | None" = None,
) -> tuple["Figure", "Axes"]:
    """
    ΔX of one trace against the reference gas's slant column, coloured as
    :func:`plot_xgas` (``color_by``, ``coloring``).

    Parameters
    ----------
    ax : Axes or None
        Draws on it; a new figure if ``None``.

    Returns
    -------
    (Figure, Axes)
    """
    with style_context():
        fig, ax = axes_or_new(ax, PANEL_SIZE)
        if xt.reference is None or not trace.has_background:
            return fig, ax
        coloring = coloring or _Coloring(xt, color_by, [trace.window])
        color = coloring.fixed(trace.gas, trace.window)
        d, de = trace.delta()
        scale, unit = xgas_unit(trace.values()[0])
        ok = np.isfinite(d) & np.isfinite(xt.plume)
        ax.errorbar(xt.plume[ok], d[ok] * scale, xerr=xt.plume_err[ok],
                    yerr=de[ok] * scale, fmt="none", color=lighten(color),
                    elinewidth=0.5, zorder=1)
        ax.scatter(xt.plume[ok], d[ok] * scale, s=_MARKER_SIZE, marker=marker,
                   zorder=2, label=trace.label,
                   **coloring.point_kwargs(trace.gas, trace.window, ok, False))
        ax.axhline(0.0, color="0.4", lw=0.6, ls=":")
        ax.set_xlabel(f"{pretty(xt.reference)} slant [molec cm$^{{-2}}$]")
        ax.set_ylabel(f"ΔX{pretty(trace.gas)} [{unit}]")
        return fig, ax


def xgas_figures(xt: "XgasTable", label: str = "", color_by: str = "gas",
                 quantities: QuantityTable | None = None) -> dict[str, Figure]:
    """
    The Xgas figures of one series.

    Parameters
    ----------
    xt : XgasTable
    label : str
        The series' name, for the titles.
    color_by : str
        See the module docstring; one scale for every panel, with a colour
        bar when it is a quantity.
    quantities : QuantityTable or None
        The series' quantities, for a ``color_by`` that names one.

    Returns
    -------
    dict of str to Figure
        By file name (:func:`~plumeIR.plotting.figure_sets.save_figures`):
        ``xgas_timeseries.png`` (the reference gas, then one row per gas,
        targets first, with a column per window); with a background, ``xgas_delta.png`` (ΔX of each
        target gas, in its target window, against the reference gas).
    """
    figures: dict[str, Figure] = {}
    gases = sorted(xt.gases, key=lambda g: not any(s.target for s in xt.traces if s.gas == g))
    if not gases:
        return figures
    windows = list(dict.fromkeys(s.window for s in xt.traces))
    coloring = _Coloring(xt, color_by, windows, quantities)
    markers = {w: MARKERS[i % len(MARKERS)] for i, w in enumerate(windows)}
    st = xt.settings
    with style_context():
        n, m = len(gases) + 1, len(windows)
        fig = Figure(figsize=(max(10.0, 2.0 + 4.0 * m), 1.2 + 2.0 * n), layout="constrained")
        axes = fig.subplots(n, m, sharex=True, sharey="row", squeeze=False)
        for j, w in enumerate(windows):
            column = [axes[0, j]]
            plot_plume_reference(xt, ax=axes[0, j])
            axes[0, j].set_title(w, fontsize=9)
            for ax, g in zip(axes[1:, j], gases):
                if any(s.gas == g and s.window == w for s in xt.traces):
                    plot_xgas(xt, g, markers=markers, coloring=coloring, window=w, ax=ax)
                    column.append(ax)
                else:
                    ax.set_axis_off()
            for ax in column[:-1]:
                ax.set_xlabel("")
            column[-1].tick_params(labelbottom=True)
        # A row's label goes on its first panel drawn.
        for row in axes:
            shown = [ax for ax in row if ax.axison]
            shown[0].tick_params(labelleft=True)
            for ax in shown[1:]:
                ax.set_ylabel("")
        note = ("background ±1σ from out-of-plume spectra" if xt.has_background
                else "no background: no spectrum out of plume")
        coloring.colorbar(fig, axes.ravel().tolist())
        fig.suptitle(f"Xgas{': ' + label if label else ''} (filled: sun fraction ≥ "
                     f"{st.min_visible:g}; {note})")
        figures["xgas_timeseries.png"] = fig

        with_bg = [s for s in (xt.get(g) for g in gases) if s.target and s.has_background]
        if with_bg and xt.reference is not None:
            fig = Figure(figsize=(6.4, 1.0 + 2.7 * len(with_bg)), layout="constrained")
            axes = np.atleast_1d(fig.subplots(len(with_bg), 1, squeeze=False)[:, 0])
            for ax, s in zip(axes, with_bg):
                plot_delta_x(xt, s, marker=markers[s.window], coloring=coloring, ax=ax)
                ax.set_title(s.label, fontsize=9, loc="left")
            coloring.colorbar(fig, axes)
            fig.suptitle(f"Plume excess against {pretty(xt.reference)}"
                         f"{': ' + label if label else ''}")
            figures["xgas_delta.png"] = fig
    return figures
