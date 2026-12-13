"""
One gas ratio of a series: every spectrum with its 1σ errors, the regression
line, the intercept, and where known the ambient background.

    fig, ax = plot_ratio(results, "HCl", "SO2")                  # a new figure
    fig, ax = plot_ratio(results, "HCl", "SO2", ax=ax, legend=False)

``results`` is a :class:`~plumeIR.series.results.SeriesResults`: a run's
(``plumeIR.run``, ``RunSession.results``) or a reopened folder's
(``plumeIR.load_results``).  :class:`RatioPlot` is the same drawing held for
retuning: a layout creates it once and calls :meth:`RatioPlot.update` with
its own choices (the live canvas regresses the latest spectra and rings the
newest; the inspector rings the one selected).

The look follows v2's analysis canvas
(``plumeIR_v2_archive/plotting.py::makeAnalysisCanvas``, line 40): blue
points, red newest, black dashed regression.  Was
``plotting/panels.py::RatioPanel``, which drew only from a series state,
until 2026-12-10.
"""

from __future__ import annotations

from dataclasses import replace
from typing import TYPE_CHECKING

import numpy as np
from matplotlib.lines import Line2D

from plumeIR.constants import gas_color
from plumeIR.labels import COLUMN_UNITS, pretty, with_unit
from plumeIR.plotting.coloring import NEUTRAL, PointColors, add_colorbar, point_colors
from plumeIR.plotting.scatter import (
    FAINT_ALPHA, HIGHLIGHT_SIZE, LINE_COLOR, LINE_STYLE, LINE_WIDTH, POINT_COLOR, POINT_SIZE,
    draw_faint, draw_points,
)
from plumeIR.plotting.style import (
    ANNOTATION_SIZE, PANEL_SIZE, new_figure, style_context,
)
from plumeIR.regression import REGRESSION_NAMES

if TYPE_CHECKING:
    from matplotlib.axes import Axes
    from matplotlib.figure import Figure

    from plumeIR.series.results import SeriesResults

# v2's scatter colours (the developer's choice, 2026-11-10): blue points,
# red newest.
_C_RATIO, _C_RATIO_NEWEST = POINT_COLOR, "tab:red"
_C_BACKGROUND = "0.3"

#: Faintness of the points outside the regressed latest spectra, and of
#: spectra a filter hides.
OUTSIDE_ALPHA = FAINT_ALPHA


def _fmt(v: float, digits: int = 3) -> str:
    """Compact number for a title; ``n/a`` for NaN."""
    return "n/a" if not np.isfinite(v) else f"{v:.{digits}g}"


def target_name(results: "SeriesResults", species: str) -> str:
    """
    Display name of a target column: :func:`pretty`, marked "(plume)" for a
    gas fitted in both roles (``results.dual``), whose bare name is the plume
    part only, its ambient part being ``{GAS}_atm``.  Any other quantity: its
    label.
    """
    if species not in results.targets:
        return results.quantity(species).label
    return pretty(species) + (" (plume)" if species in results.dual else "")


def quantity_unit(results: "SeriesResults", name: str, mass: bool = False) -> str:
    """Unit of a quantity; ``mass``: gas columns in g m⁻² too."""
    if results.is_column(name):
        return COLUMN_UNITS[mass or results.is_aerosol(name)]
    return results.quantity(name).unit


def ratio_colors(results: "SeriesResults", color_by: str | None,
                 keep: np.ndarray | None = None) -> PointColors | None:
    """
    One colour per spectrum (input order) for ``color_by``, the same for every
    ratio; ``None`` for ``None`` or ``'species'``, or with no spectrum.
    Spectra ``keep`` leaves out do not set the scale.
    """
    if color_by in (None, "species") or not results.n_received:
        return None
    q = results.quantities.resolve(color_by, results.spectrum_ids)
    if keep is not None and q.name != "time":
        q = replace(q, values=np.where(keep, q.values, np.nan))
    return point_colors(q)


def ratio_scope(regression: str, n: int, last: int | None = None,
                described: str | None = None) -> str:
    """
    The regression method and the spectra in it, e.g. ``'Ratios: ODR, all 418
    spectra'``; a layout states it once for every ratio it shows.

    Parameters
    ----------
    regression : str
    n : int
        Spectra received.
    last : int or None
        Only the latest ``last`` are regressed.
    described : str or None
        A filter's description, in place of "all n spectra".
    """
    method = REGRESSION_NAMES[regression]
    if last is not None:
        return f"Ratios: {method}, latest {min(n, last)} of {last} spectra"
    if described is not None:
        return f"Ratios: {method}, {described}"
    return f"Ratios: {method}, all {n} spectra"


def ratio_legend_handles(intercept: bool = True, ambient: bool = True,
                         latest: bool = False, highlight: str | None = None,
                         colored: bool = False) -> tuple[list[Line2D], list[str]]:
    """
    The key of a ratio plot.

    Parameters
    ----------
    intercept, ambient : bool
        Include the intercept line / predicted ambient point.
    latest : bool
        Only the latest spectra are regressed: the older ones are faint.
    highlight : str or None
        Name of the ringed red point ("Newest", "Selected spectrum").
    colored : bool
        The points are coloured by a quantity: neutral here.
    """
    c = NEUTRAL if colored else _C_RATIO
    handles = [Line2D([], [], ls="", marker="o", ms=POINT_SIZE, color=c, mec="none")]
    labels = ["Spectra in the regression" if latest else "Spectra"]
    if latest:
        handles.append(Line2D([], [], ls="", marker="o", ms=POINT_SIZE, color=c,
                              mec="none", alpha=OUTSIDE_ALPHA))
        labels.append("Older spectra")
    if highlight:
        handles.append(Line2D([], [], ls="", marker="o", ms=HIGHLIGHT_SIZE,
                              mfc=_C_RATIO_NEWEST, mec="k", mew=0.5))
        labels.append(highlight)
    handles.append(Line2D([], [], ls=LINE_STYLE, color=LINE_COLOR, lw=LINE_WIDTH))
    labels.append("Regression")
    if intercept:
        handles.append(Line2D([], [], ls="--", color=_C_RATIO, lw=0.9))
        labels.append("Intercept")
    if ambient:
        handles.append(Line2D([], [], ls=":", marker="s", ms=5,
                              color=_C_BACKGROUND, mfc=_C_BACKGROUND,
                              mec="k", mew=0.6, lw=1.2))
        labels.append("Ambient (predicted)")
    return handles, labels


class RatioPlot:
    """
    One ratio drawn into an Axes, kept for retuning.

    Creates its fixed artists once; :meth:`update` redraws the points and
    moves the lines.  Create and update it inside
    :func:`~plumeIR.plotting.style.style_context`.

    No legend inside the axes: the numbers (slope, intercept, ambient) go in
    the title, and the key (:func:`ratio_legend_handles`) is placed by the
    caller, once for every ratio a layout shows.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
    pair : (str, str)
        ``(y, x)``, e.g. ``('HCl', 'SO2')``.
    """

    def __init__(self, ax: "Axes", pair: tuple[str, str]) -> None:
        self.ax, self.pair = ax, tuple(pair)
        self._points: list = []          # error-bar containers, redrawn each update
        (self._highlight,) = ax.plot([], [], ls="", marker="o", ms=HIGHLIGHT_SIZE,
                                     mfc=_C_RATIO_NEWEST, mec="k", mew=0.5,
                                     zorder=4, label="Newest")
        (self._line,) = ax.plot([], [], ls=LINE_STYLE, color=LINE_COLOR, lw=LINE_WIDTH, zorder=3,
                                label=f"{self._name()} = waiting...")
        self._intercept = ax.axhline(np.nan, ls="--", color=_C_RATIO, lw=0.9,
                                     zorder=3, label="Intercept")
        self._bg_y = ax.axhline(np.nan, ls=":", color=_C_BACKGROUND, lw=1.2,
                                zorder=3, label="Background")
        self._bg_x = ax.axvline(np.nan, ls=":", color=_C_BACKGROUND, lw=1.2,
                                zorder=3)
        (self._ambient,) = ax.plot([], [], ls="", marker="s", ms=6,
                                   mfc=_C_BACKGROUND, mec="k", mew=0.6,
                                   zorder=5, label="Ambient")
        self._labelled = False

    def _name(self, results: "SeriesResults | None" = None) -> str:
        """``'HCl/SO2'``; the slope of two columns only is a ratio."""
        if results is None:
            return "/".join(map(pretty, self.pair))
        if not all(map(results.is_column, self.pair)):
            return "Slope"
        return "/".join(pretty(n) if n in results.targets else target_name(results, n)
                        for n in self.pair)

    def _draw_points(self, x, y, sx, sy, alpha: float, color,
                     rgba: np.ndarray | None = None) -> None:
        self._points += draw_points(self.ax, x, y, sx, sy, color=color, rgba=rgba,
                                    alpha=alpha)

    def update(self, results: "SeriesResults", *, regression: str | None = None,
               last: int | None = None, keep: np.ndarray | None = None,
               highlight: int | None = None, colors: PointColors | None = None,
               color=None) -> None:
        """
        Draw the ratio as ``results`` holds it.

        Parameters
        ----------
        results : SeriesResults
        regression : str or None
            ``'odr'``, ``'siegel'`` or ``'theil'``;
            ``results.regression`` if ``None``.
        last : int or None
            Regress only the latest ``last`` spectra and draw the older ones
            faint (a live display); every spectrum if ``None``.
        keep : np.ndarray of bool or None
            Spectra to show and regress, in input order; the rest are drawn
            faint grey and set no axis limits.  Every one if ``None``.
        highlight : int or None
            Position (input order) of a spectrum to ring in red: the newest,
            or the one selected.
        colors : PointColors or None
            One colour per spectrum (:func:`ratio_colors`); the error bars are
            then neutral.
        color
            Colour of the points without ``colors``; blue if ``None``.
        """
        regression = regression or results.regression
        if not self._labelled:
            mass = results.is_mass_ratio(self.pair)
            for name, set_label in ((self.pair[1], self.ax.set_xlabel),
                                    (self.pair[0], self.ax.set_ylabel)):
                set_label(with_unit(target_name(results, name),
                                    quantity_unit(results, name, mass)))
            self._labelled = True

        for container in self._points:
            container.remove()
        self._points = []
        x_all, y_all, sx_all, sy_all = results.ratio_points(self.pair)
        hidden = None
        if keep is not None:
            hidden = x_all[~keep], y_all[~keep]
            x_all = np.where(keep, x_all, np.nan)
        rgba = None if colors is None else colors.rgba
        color = NEUTRAL if rgba is not None else (_C_RATIO if color is None else color)

        def draw(part: slice, alpha: float) -> None:
            self._draw_points(x_all[part], y_all[part], sx_all[part], sy_all[part], alpha,
                              color, None if rgba is None else rgba[part])

        if last is not None:
            # Older than the latest: faint.  The latest: full.
            n_old = max(len(x_all) - last, 0)
            draw(slice(None, n_old), OUTSIDE_ALPHA)
            draw(slice(n_old, None), 1.0)
        else:
            draw(slice(None), 1.0)
        if highlight is None or not len(x_all):
            self._highlight.set_data([], [])
        else:
            x, y, _, _ = results.ratio_points(self.pair)
            self._highlight.set_data([float(x[highlight])], [float(y[highlight])])

        fit = results.ratio_fit(self.pair, last, regression=regression, keep=keep)
        if fit is None:
            self._line.set_data([], [])
            self._intercept.set_ydata([np.nan, np.nan])
            headline = f"{self._name(results)} = {'waiting...' if last is not None else 'n/a'}"
        else:
            xs = np.array([np.nanmin(x_all), np.nanmax(x_all)])
            self._line.set_data(xs, fit.slope * xs + fit.intercept)
            err = "" if not np.isfinite(fit.slope_err) else f" ± {_fmt(fit.slope_err, 2)}"
            headline = f"{self._name(results)} = {_fmt(fit.slope, 4)}{err}"
            self._intercept.set_ydata([fit.intercept, fit.intercept])

        x_bg, y_bg = results.ratio_background(self.pair)
        show_intercept = fit is not None and not np.isfinite(x_bg)
        if not show_intercept:
            self._intercept.set_ydata([np.nan, np.nan])
        self._bg_y.set_ydata([y_bg, y_bg])
        self._bg_x.set_xdata([x_bg, x_bg])
        has_bg = bool(np.isfinite(y_bg) or np.isfinite(x_bg))
        if has_bg:
            # No-plume point: each gas at its background, or zero without one.
            x_amb = x_bg if np.isfinite(x_bg) else 0.0
            y_amb = y_bg if np.isfinite(y_bg) else 0.0
            self._ambient.set_data([x_amb], [y_amb])
            if fit is not None:
                xs = np.array([min(np.nanmin(x_all), x_amb),
                               max(np.nanmax(x_all), x_amb)])
                self._line.set_data(xs, fit.slope * xs + fit.intercept)
        else:
            self._ambient.set_data([], [])
        # The slope, and the rest beneath it: side by side they overlap in a
        # narrow axes.
        details = []
        if show_intercept:
            details.append(f"intercept {_fmt(fit.intercept)}")
        if has_bg:
            details.append(f"ambient {_fmt(y_amb)}" if x_amb == 0.0
                           else f"ambient ({_fmt(x_amb)}, {_fmt(y_amb)})")
        self.ax.set_title("\n".join(filter(None, [headline, ", ".join(details)])),
                          loc="left", fontsize=ANNOTATION_SIZE + 2)
        self.ax.relim()
        self.ax.autoscale_view()
        if hidden is not None:
            # Last, so the limits stay the shown spectra's.
            self._points.append(draw_faint(self.ax, *hidden))


def plot_ratio(results: "SeriesResults", y: str, x: str, ax: "Axes | None" = None, *,
               regression: str | None = None, keep: np.ndarray | None = None,
               highlight: int | None = None, color_by: str | None = None,
               legend: bool = True, scope: str | None = None,
               ) -> tuple["Figure", "Axes"]:
    """
    Draw one ratio of a series: ``y`` against ``x``.

    Parameters
    ----------
    results : SeriesResults
    y, x : str
        Target columns, or any quantity of the results (``'FIT1_fov'``).
    ax : Axes or None
        A new figure (6.4 × 4.4 in) when ``None``.
    regression : str or None
        ``'odr'``, ``'siegel'``, ``'theil'``; ``results.regression``
        if ``None``.
    keep : np.ndarray of bool or None
        Spectra to show and regress (input order); the rest faint grey.
    highlight : int or None
        Position of a spectrum to ring in red ("Selected spectrum").
    color_by : str or None
        A quantity to colour the points by (with a colour bar), ``'species'``
        for the y gas's colour, or ``None`` for blue.
    legend : bool
        The key below the figure (a new figure) or inside the axes (axes
        given); ``False`` for a layout that places one key for several.
    scope : str or None
        Title of the key; the regression and spectra (:func:`ratio_scope`)
        if ``None``.

    Returns
    -------
    fig : matplotlib.figure.Figure
    ax : matplotlib.axes.Axes
    """
    pair = (y, x)
    regression = regression or results.regression
    if keep is not None:
        keep = np.asarray(keep, dtype=bool)
    with style_context():
        own = ax is None
        if own:
            ax = new_figure(PANEL_SIZE).add_subplot()
        fig = ax.figure
        colors = ratio_colors(results, color_by, keep)
        color = gas_color(y) if color_by == "species" else None
        RatioPlot(ax, pair).update(results, regression=regression, keep=keep,
                                   highlight=highlight, colors=colors, color=color)
        if colors is not None:
            add_colorbar(fig, ax, colors.norm, colors.label, colors.is_time,
                         extend=colors.extend)
        if legend:
            x_bg, y_bg = results.ratio_background(pair)
            key = ratio_legend_handles(
                intercept=not np.isfinite(x_bg),
                ambient=bool(np.isfinite(x_bg) or np.isfinite(y_bg)),
                highlight="Selected spectrum" if highlight is not None else None,
                colored=colors is not None)
            title = scope if scope is not None else ratio_scope(regression, results.n_received)
            if own:
                fig.legend(*key, loc="outside lower center", ncol=4, frameon=False,
                           title=title)
            else:
                ax.legend(*key, fontsize=ANNOTATION_SIZE + 1, title=title)
    return fig, ax
