"""
One quantity against another, and the drawing every scatter of plumeIR shares.

    fig, ax = plot_scatter(x, y)                    # two Quantity, a new figure
    fig, ax = plot_scatter(x, y, ax=ax, fit=fit)    # into mine, with a line

One look for every scatter (developer, 2026-12-10): the run's ratio figures,
``plumeIR plot ratio``, the analysis window scatter, the analysis overview
and the preprocessing correlations draw their points with
:func:`draw_points` (circles with 1σ error bars, or one colour per spectrum
by a quantity), the spectra they set aside with :func:`draw_faint`, and a
fitted line with :func:`draw_fit_line` (black, dashed).  Each keeps its own
extra lines and notes on top: the intercept and ambient point of a ratio
(``plotting/ratio.py``), the window and the pooled line of the analysis.

The look is the run's ratio figure's, after v2's analysis canvas
(``plumeIR_v2_archive/plotting.py::makeAnalysisCanvas``, line 40).  Until
2026-12-10 each of the five drew its own.
"""

from __future__ import annotations

from typing import TYPE_CHECKING

import numpy as np

from plumeIR.exceptions import PlumeIRError
from plumeIR.labels import pretty
from plumeIR.plotting.coloring import NEUTRAL, PointColors, add_colorbar
from plumeIR.plotting.style import ANNOTATION_SIZE, PANEL_SIZE, new_figure, style_context
from plumeIR.regression import REGRESSION_NAMES

if TYPE_CHECKING:
    from matplotlib.axes import Axes
    from matplotlib.figure import Figure

    from plumeIR.quantities import Quantity
    from plumeIR.regression import RatioFit

#: Colour of the points without a colouring (v2's scatter blue).
POINT_COLOR = "tab:blue"
#: Diameter of a point [pt], and the same as an area [pt²] for a coloured one
#: (``scatter``), so colouring does not change the size (developer,
#: 2026-12-11: 2.5 pt, v2's, was too small).
POINT_SIZE = 3.5
POINT_AREA = POINT_SIZE ** 2
#: Diameter of the ringed spectrum (newest, selected) [pt].
HIGHLIGHT_SIZE = 6.0
#: Area of a faint, set-aside spectrum [pt²] (3 pt across).
FAINT_AREA = 9.0
#: Colour and style of a fitted line.
LINE_COLOR, LINE_STYLE, LINE_WIDTH = "k", "--", 1.2
#: Faintness of the spectra set aside (older, filtered out, outside a window).
FAINT_ALPHA = 0.25


def draw_points(ax: "Axes", x, y, sx=None, sy=None, *, color=POINT_COLOR,
                rgba: np.ndarray | None = None, alpha: float = 1.0,
                label: str | None = None, zorder: float = 2, marker: str = "o") -> list:
    """
    Points with their 1σ error bars: the shared look of every scatter.

    Parameters
    ----------
    ax : Axes
    x, y : array_like
        ``x`` may be times (``datetime64``): a series panel.
    sx, sy : array_like or None
        1σ errors; no bars where ``None``.
    color
        Colour of the points (and bars); with ``rgba`` the bars only.
    rgba : np.ndarray or None
        One colour per point, shape ``(n, 4)`` (``PointColors.rgba``), drawn
        over the bars' own markers, which set the axis limits.
    alpha : float
    label : str or None
        For a legend.
    zorder : float
    marker : str
        Several quantities on one axis take different markers.

    Returns
    -------
    list
        The artists drawn (empty when no point is finite), so a caller that
        redraws can remove them.
    """
    x, y = np.asarray(x), np.asarray(y, float)
    x_ok = ~np.isnat(x) if x.dtype.kind == "M" else np.isfinite(x := x.astype(float))
    if not np.any(x_ok & np.isfinite(y)):
        return []
    drawn = [ax.errorbar(x, y, xerr=sx, yerr=sy, fmt=marker, ms=POINT_SIZE, color=color,
                         mec="none", ecolor=color, elinewidth=0.5, capsize=0,
                         alpha=alpha, zorder=zorder, label=label)]
    if rgba is not None:
        drawn.append(ax.scatter(x, y, s=POINT_AREA, c=rgba, lw=0, alpha=alpha,
                                marker=marker, zorder=zorder + 0.5))
    return drawn


def draw_faint(ax: "Axes", x, y, *, rgba: np.ndarray | None = None,
               label: str | None = None, keep_limits: bool = True):
    """
    Spectra set aside, faint and small, behind everything.

    Parameters
    ----------
    ax : Axes
    x, y : array_like
    rgba : np.ndarray or None
        One colour per point; neutral grey if ``None``.
    label : str or None
    keep_limits : bool
        Leave the axis limits to the other points (drawn first).

    Returns
    -------
    matplotlib.collections.PathCollection
    """
    if keep_limits:
        xlim, ylim = ax.get_xlim(), ax.get_ylim()
        auto = ax.get_autoscalex_on(), ax.get_autoscaley_on()
    paint = {"color": NEUTRAL} if rgba is None else {"c": rgba}
    artist = ax.scatter(x, y, s=FAINT_AREA, lw=0, alpha=FAINT_ALPHA, zorder=1.5, label=label,
                        **paint)
    if keep_limits:
        ax.set_xlim(xlim, auto=auto[0])
        ax.set_ylim(ylim, auto=auto[1])
    return artist


def draw_fit_line(ax: "Axes", x_ends, slope: float, intercept: float, *,
                  label: str | None = None, keep_ylim: bool = False):
    """
    A fitted line ``y = slope·x + intercept`` between two x values.

    Parameters
    ----------
    ax : Axes
    x_ends : array_like
        The line's two x values.
    slope, intercept : float
    label : str or None
    keep_ylim : bool
        The points set the y range, not a steep line.

    Returns
    -------
    matplotlib.lines.Line2D
    """
    xs = np.asarray(x_ends, float)
    limits = ax.get_ylim()
    (line,) = ax.plot(xs, slope * xs + intercept, ls=LINE_STYLE, color=LINE_COLOR,
                      lw=LINE_WIDTH, zorder=3, label=label)
    if keep_ylim:
        ax.set_ylim(limits)
    return line


def _short(q: "Quantity") -> str:
    return pretty(q.species) if q.species else q.label


def describe_fit(x: "Quantity", y: "Quantity", fit: "RatioFit") -> str:
    """``'HCl/SO2 = 0.0376 ± 0.0007 (ODR, 418 spectra)'``."""
    err = f" ± {fit.slope_err:.2g}" if np.isfinite(fit.slope_err) else ""
    name = f"{_short(y)}/{_short(x)}" if x.species and y.species else "slope"
    how = REGRESSION_NAMES[fit.method]
    if fit.method == "odr" and not np.isfinite(fit.mswd):
        how += ", unweighted"
    return f"{name} = {fit.slope:.4g}{err} ({how}, {fit.n} spectra)"


def plot_scatter(x: "Quantity", y: "Quantity", ax: "Axes | None" = None, *,
                 fit: "RatioFit | None" = None, colors: PointColors | None = None,
                 color=None, errors: bool = True, title: str | None = None,
                 note: str = "") -> tuple["Figure", "Axes"]:
    """
    Draw one quantity against another.

    Parameters
    ----------
    x, y : Quantity
        Any two quantities of a series (``QuantityTable.resolve``); times are
        not accepted: that is a series.
    ax : Axes or None
        A new figure (6.4 × 4.4 in) when ``None``.
    fit : RatioFit or None
        A line to draw across the points (``regression.fit_ratio``).
    colors : PointColors or None
        One colour per spectrum, with a colour bar.
    color
        Colour of the points without ``colors``; blue if ``None``.
    errors : bool
        1σ error bars.
    title : str or None
        The fit's slope (:func:`describe_fit`), or the number of spectra, if
        ``None``.
    note : str
        Written under the figure.

    Returns
    -------
    fig : matplotlib.figure.Figure
    ax : matplotlib.axes.Axes

    Raises
    ------
    PlumeIRError
        If a side is time, or no spectrum has both quantities.
    """
    for q in (x, y):
        if q.name == "time":
            raise PlumeIRError("time is not one side of a scatter: plot a series instead")
    ok = np.isfinite(x.values) & np.isfinite(y.values)
    if not ok.any():
        raise PlumeIRError(f"no spectrum selected has both {y.name} and {x.name}")
    with style_context():
        if ax is None:
            ax = new_figure(PANEL_SIZE).add_subplot()
        fig = ax.figure
        bars = errors and x.errors is not None and y.errors is not None
        draw_points(ax, x.values, y.values, x.errors if bars else None,
                    y.errors if bars else None,
                    color=NEUTRAL if colors is not None else (color or POINT_COLOR),
                    rgba=None if colors is None else colors.rgba)
        if fit is not None:
            draw_fit_line(ax, [x.values[ok].min(), x.values[ok].max()], fit.slope,
                          fit.intercept, keep_ylim=True)
        ax.set_xlabel(x.axis_label)
        ax.set_ylabel(y.axis_label)
        if title is None:
            title = describe_fit(x, y, fit) if fit is not None else f"{int(ok.sum())} spectra"
        ax.set_title(title, loc="left", fontsize=ANNOTATION_SIZE + 2)
        if colors is not None:
            add_colorbar(fig, ax, colors.norm, colors.label, colors.is_time,
                         extend=colors.extend)
        if note:
            fig.supxlabel(note, fontsize=ANNOTATION_SIZE, color="0.3")
    return fig, ax
