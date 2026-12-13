"""
The command line's analysis canvas: every panel in one window, as v2.

Replicates the look of v2's ``makeAnalysisCanvas`` / ``updateAnalysisCanvas``
(``plumeIR_v2_archive/plotting.py``, lines 40 and 216) — three bands, redrawn
after every spectrum: the fits (one column per window, residual beneath), the
target time series, and one panel per ratio — but not their structure: the
numbers live in a :class:`~plumeIR.series.results.SeriesResults`, what is shown
of them in a :class:`~plumeIR.layouts.view_state.ViewState`, the drawing in
the plots (``plotting/fit.py``, ``ratio.py``, ``series.py``), and this module
arranges them and owns the figure.  The panels (:class:`TimeSeriesPanel`,
:class:`RatioPanel`) tell a plot what the view's choices mean (the scroll
window, the filter, the newest or selected spectrum); they were
``plotting/panels.py`` until 2026-12-11, whose drawing had moved into the plots.  A GUI arranges the same plots its
own way.

No legend sits inside a plot (developer's choice, 2026-11-10: maximum
visibility): what the line styles and markers mean is the same for every
panel of a kind, so a panel only *offers* that key and the canvas places one
key per kind outside the plots.  ``live=False`` gives a panel's whole-series
form, used for the final figures and for a finished series: every spectrum
shown and regressed, no scroll highlight.

This is the only plotting module that uses ``pyplot``, and only for the live
window (``interactive=True``).  A canvas that is only saved — snapshots,
final figures, a headless run — is a plain ``matplotlib.figure.Figure`` and
never touches a GUI backend, so it works on a server without a display.

Only the process that reads the run's stream draws, so a parallel run's
workers never import any of this.
"""

from __future__ import annotations

import logging
from pathlib import Path

import numpy as np
from matplotlib.figure import Figure

from plumeIR.plotting.style import ANNOTATION_SIZE, style_context
from plumeIR.config.keys import PATH_SECTION
from plumeIR.plotting.coloring import add_colorbar
from plumeIR.plotting.figure_sets import run_figures
from plumeIR.plotting.fit import FitPlot, continuum_label, fit_legend_handles
from plumeIR.constants import gas_color
from plumeIR.plotting.ratio import (
    OUTSIDE_ALPHA, RatioPlot, ratio_legend_handles, ratio_scope,
)
from plumeIR.plotting.series import ScaledSeriesPlot
from plumeIR.layouts.view_state import ViewState
from plumeIR.series.results import SeriesResults

logger = logging.getLogger(__name__)

#: Resolution of the canvas snapshots written after each spectrum.
FRAME_DPI = 100


# =============================================================================
# Time series
# =============================================================================

class TimeSeriesPanel:
    """
    A series' quantities against time, each scaled to its range: a
    :class:`~plumeIR.plotting.series.ScaledSeriesPlot` told what the view's
    choices mean.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
    species : sequence of str or None
        Targets or other quantities to show; ``view.series`` if ``None`` (set
        on the first update).
    live : bool
        Show the latest ``view.scroll`` spectra (``True``) or all; the
        selected spectrum is marked in the whole-series form only.
    """

    def __init__(self, ax: "Axes", species=None, live: bool = True) -> None:
        self.ax, self.live = ax, live
        self.plot = ScaledSeriesPlot(ax, species)

    @property
    def species(self) -> list[str] | None:
        """The quantities shown."""
        return self.plot.names

    def update(self, results: SeriesResults, view: ViewState) -> None:
        """Redraw from the results, as the view shows them."""
        self.plot.update(results, names=view.series, last=view.scroll if self.live else None,
                         keep=view.kept, cursor=None if self.live else view.selected)


# =============================================================================
# Ratio
# =============================================================================

class RatioPanel:
    """
    One ratio of a series: a :class:`~plumeIR.plotting.ratio.RatioPlot`
    told what the view's choices mean.

    Live (``live=True``): the latest ``view.scroll`` spectra regressed, the
    older faint, the newest ringed red.  Whole series (``live=False``): every
    spectrum regressed; while inspecting, the selected one ringed.  The
    filter (``view.kept``) and the colouring (``view.color_by``) apply in
    both.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
    pair : (str, str)
        ``(y, x)``, e.g. ``('HCl', 'SO2')``.
    live : bool
    mark_last : bool
        Whole-series form only: ring the spectrum that arrived last (whose
        fits a canvas shows) when none is selected.
    """

    #: Faintness of the points outside the scroll window.
    OUTSIDE_ALPHA = OUTSIDE_ALPHA

    def __init__(self, ax: "Axes", pair: tuple[str, str], live: bool = True,
                 mark_last: bool = False) -> None:
        self.ax, self.pair, self.live, self.mark_last = ax, tuple(pair), live, mark_last
        self.plot = RatioPlot(ax, pair)

    @staticmethod
    def scope(results: SeriesResults, view: ViewState, live: bool = True) -> str:
        """The regression method and window, common to every ratio panel."""
        return ratio_scope(view.regression, results.n_received,
                           last=view.scroll if live else None,
                           described=view.note() or None)

    @staticmethod
    def legend_handles(intercept: bool = True, ambient: bool = True,
                       live: bool = True, selected: bool = False,
                       colored: bool = False, last: bool = False) -> tuple[list, list[str]]:
        """
        The key of every ratio panel (:func:`~plumeIR.plotting.ratio.ratio_legend_handles`).

        Parameters
        ----------
        intercept, ambient : bool
            Include the intercept line / predicted ambient point.
        live : bool
            Include the scroll window and newest point (live form).
        selected : bool
            Include the inspected spectrum's point (whole-series form).
        colored : bool
            The points are coloured (``ViewState.color_by``).
        last : bool
            Include the last spectrum's point (whole-series form, ``mark_last``).
        """
        highlight = ("Newest" if live else "Selected spectrum" if selected
                     else "Last spectrum" if last else None)
        return ratio_legend_handles(intercept, ambient, latest=live,
                                    highlight=highlight, colored=colored)

    def update(self, results: SeriesResults, view: ViewState) -> None:
        """Redraw from the results, as the view shows them."""
        if self.live:
            highlight = view.selected if view.selected is not None else results.newest
        elif view.selected is not None:
            highlight = view.selected
        else:
            highlight = results.newest if self.mark_last else None
        self.plot.update(
            results, regression=view.regression,
            last=view.scroll if self.live else None, keep=view.kept,
            highlight=highlight, colors=view.point_colors(results),
            color=gas_color(self.pair[0]) if view.color_by == "species" else None)


# =============================================================================
# The canvas
# =============================================================================

def _ratio_key(results: SeriesResults, view: ViewState) -> dict[str, bool]:
    """Which optional entries the ratio key needs: intercept and ambient."""
    bgs = [results.ratio_background(pair) for pair in results.ratios]
    return {"intercept": any(not np.isfinite(x) for x, _ in bgs),
            "ambient": any(np.isfinite(x) or np.isfinite(y) for x, y in bgs),
            "colored": view.color_by is not None}


class _WindowFit:
    """A window's :class:`FitPlot` on the canvas, following the fit the view shows."""

    def __init__(self, axes, window: str, title: str | None) -> None:
        self.window, self.ax = window, axes[0]
        self.plot = FitPlot(axes, title=title or window)

    def update(self, results: SeriesResults, view: ViewState) -> None:
        fit = view.fits(results).get(self.window)
        if fit is not None:
            self.plot.update(fit, view.spec_type(results))


def _figsize(n_fits: int, n_ratios: int) -> tuple[float, float]:
    """
    Canvas size [in]: 16:10, widening with the number of columns.

    Sized to fit a standard screen (developer, 2026-11-10): at most
    15 × 9.4 in, i.e. 1500 × 940 px at 100 dpi, inside 1920 × 1080 and
    1440 × 900.  Replaces v2's 2:1 sizes (``makeAnalysisCanvas``, lines 87-92),
    which left the ratio band too short once the legends moved out of the plots.
    """
    columns = max(n_fits, n_ratios, 1)
    width = 10.0 if columns == 1 else 12.8 if columns == 2 else 15.0
    return width, width / 1.6


class AnalysisCanvas:
    """
    One figure with a fit panel per window, the time series and the ratios.

    Parameters
    ----------
    results : SeriesResults
        Supplies the windows, targets and ratios to lay out.
    view : ViewState
        What is shown of them (the quantities of the time series, the fits
        of a finished series).
    titles : dict or None
        Fit-panel title per window label (:func:`~plumeIR.plotting.fit.window_titles`).
    label : str
        Shown in the top-left corner (the geometry, as v2).
    interactive : bool
        Open a live window (pyplot).  ``False`` builds an off-screen figure
        for saving only.
    live : bool
        Panels in their live form (latest ``scroll`` regressed and
        highlighted) or their whole-series form.
    mark_last : bool
        Whole-series form: ring the last spectrum in the ratios, the one whose
        fits the fit panels show (the final ``canvas.png``).
    """

    def __init__(self, results: SeriesResults, view: ViewState, titles: dict | None = None,
                 label: str = "", interactive: bool = False,
                 live: bool = True, mark_last: bool = False) -> None:
        self.interactive = interactive
        self.closed = False
        windows = results.window_labels if results.has_spectra else list(view.fits(results))
        # The path window (*PATH) is a diagnostic with no targets: it has no
        # place among the fits (developer, 2026-11-18).  Its fit is still
        # stored and written as fit_PATH.png with the final figures.
        windows = [w for w in windows if w != PATH_SECTION]
        titles = titles or {}
        self.live, self.mark_last = live, mark_last and not live
        n_fits, n_ratios = len(windows), len(results.ratios)

        with style_context():
            if interactive:
                import matplotlib.pyplot as plt
                self.fig = plt.figure(figsize=_figsize(n_fits, n_ratios),
                                      layout="constrained")
                self.fig.canvas.mpl_connect("close_event", self._on_close)
            else:
                self.fig = Figure(figsize=_figsize(n_fits, n_ratios),
                                  layout="constrained")

            # Bands top to bottom: fits, time series, ratios (v2's 5:2:3, ratios
            # a little taller for their two-line titles).
            # A finished series loaded from its table has no fits.
            bands = ([5] if n_fits else []) + [2] + ([3.5] if n_ratios else [])
            gs = self.fig.add_gridspec(len(bands), 1, height_ratios=bands)
            row = iter(range(len(bands)))
            self.panels: list = []
            self._colorbar = None       # of the ratios, once a spectrum has arrived
            self._has_fits = bool(n_fits)
            if n_fits:
                gs_fit = gs[next(row)].subgridspec(2, n_fits, height_ratios=[4, 1])
                for i, w in enumerate(windows):
                    ax = self.fig.add_subplot(gs_fit[0, i])
                    ax_res = self.fig.add_subplot(gs_fit[1, i], sharex=ax)
                    self.panels.append(_WindowFit((ax, ax_res), w, titles.get(w)))
            self.panels.append(TimeSeriesPanel(self.fig.add_subplot(gs[next(row)]),
                                               view.series, live=live))
            if n_ratios:
                gs_ratio = gs[next(row)].subgridspec(1, n_ratios)
                for i, pair in enumerate(results.ratios):
                    self.panels.append(RatioPanel(
                        self.fig.add_subplot(gs_ratio[0, i]), pair, live=live,
                        mark_last=self.mark_last and bool(n_fits)))

            # One key for every plot, below the figure (the developer's choice,
            # 2026-11-10): no legend inside a plot.
            self._key = None
            self._draw_key(results, view)
            self._title = self.fig.suptitle("Waiting for spectrum...",
                                            fontweight="bold")
            if label:
                self.fig.text(0.005, 0.995, label.upper(), ha="left", va="top",
                              fontsize=ANNOTATION_SIZE + 3, fontstyle="italic")
        if interactive:
            plt.show(block=False)

    def _draw_key(self, results: SeriesResults, view: ViewState) -> None:
        """The key below the figure (replacing the one there is)."""
        handles, labels = [], []
        if self._has_fits:
            h, l = fit_legend_handles(continuum_label(results.geometry))
            handles += h; labels += l
        if results.ratios:
            h, l = RatioPanel.legend_handles(**_ratio_key(results, view), live=self.live,
                                             selected=results.archive is not None
                                             and not self.mark_last,
                                             last=self.mark_last and self._has_fits)
            handles += h; labels += l
        if self._key is not None:
            self._key.remove()
            self._key = None
        if handles:
            self._key = self.fig.legend(handles, labels, loc="outside lower center",
                                        ncol=min(len(handles), 9), frameon=False,
                                        title_fontsize=ANNOTATION_SIZE + 2)
        self._key_colored = view.color_by is not None

    def _on_close(self, _event) -> None:
        self.closed = True
        logger.info("Plot window closed; the run continues")

    def update(self, results: SeriesResults, view: ViewState) -> None:
        """Move every panel to ``results`` as ``view`` shows them and redraw
        (the window, if live)."""
        with style_context():
            for panel in self.panels:
                panel.update(results, view)
            self._update_colorbar(results, view)
            if self._key_colored != (view.color_by is not None):
                self._draw_key(results, view)
            if self._key is not None and results.ratios:
                self._key.set_title(RatioPanel.scope(results, view, self.live))
            n = results.n_spectra or results.n_received
            if not results.n_received:
                text = "Waiting for spectrum..."
            elif view.selected is not None:
                some = "" if view.kept is None else f" ({int(view.kept.sum())} shown)"
                text = f"Spectrum {view.selected + 1} of {n}{some}: {view.spectrum_id(results)}"
            elif self.live:
                text = f"Spectrum {results.n_received} of {n}: {results.latest_id}"
            else:
                text = f"{results.n_received} of {n} spectra"
            self._title.set_text(text)
            if self.interactive and not self.closed:
                self.fig.canvas.draw_idle()
                self.fig.canvas.flush_events()

    def _update_colorbar(self, results: SeriesResults, view: ViewState) -> None:
        """One colour bar for the ratio panels, following the series and ``color_by``."""
        colors = view.point_colors(results)
        axes = [p.ax for p in self.panels if isinstance(p, RatioPanel)]
        # Its label says what it shows: another quantity needs another bar.
        if self._colorbar is not None and (
                colors is None or self._colorbar.ax.get_ylabel() != colors.label):
            self._colorbar.remove()
            self._colorbar = None
        if colors is None or not axes:
            return
        if self._colorbar is None:
            self._colorbar = add_colorbar(self.fig, axes, colors.norm, colors.label,
                                          colors.is_time, extend=colors.extend)
        else:
            self._colorbar.mappable.set_clim(colors.norm.vmin, colors.norm.vmax)

    def save(self, path: Path, dpi: int | None = None) -> Path:
        """Write the canvas as it stands to ``path``."""
        with style_context():
            self.fig.savefig(path, dpi=dpi)
        return path

    def hold(self) -> None:
        """Keep a live window open until the user closes it (blocks)."""
        if self.interactive and not self.closed:
            import matplotlib.pyplot as plt
            plt.show()

    def close(self) -> None:
        """Release the figure."""
        if self.interactive:
            import matplotlib.pyplot as plt
            plt.close(self.fig)
        self.closed = True


def canvas_figure(results: SeriesResults, view: ViewState, titles: dict | None = None,
                  label: str = "") -> Figure:
    """
    The whole-series canvas as a figure (``canvas.png``): every spectrum
    shown and regressed, the last one ringed in the ratios.

    The canvas is a layout, so its page is made here and not in
    ``plotting/figure_sets.py`` (developer, 2026-12-11); the rest of what
    ``--save-plots`` writes is :func:`~plumeIR.plotting.figure_sets.run_figures`.

    Parameters
    ----------
    results : SeriesResults
    view : ViewState
    titles : dict or None
        Fit-panel titles (:func:`~plumeIR.plotting.fit.window_titles`).
    label : str
        Corner label.

    Returns
    -------
    matplotlib.figure.Figure
    """
    canvas = AnalysisCanvas(results, view, titles or {}, label=label, live=False,
                            mark_last=True)
    canvas.update(results, view)
    return canvas.fig


def final_figures(results: SeriesResults, view: ViewState, titles: dict | None = None,
                  label: str = "") -> dict[str, Figure]:
    """
    What ``--save-plots`` writes at the end of a run (and ``plumeIR plot
    canvas``): :func:`canvas_figure`, then
    :func:`~plumeIR.plotting.figure_sets.run_figures` with the view's
    choices (the fits it shows, filter, colours, highlight).
    """
    return {"canvas.png": canvas_figure(results, view, titles, label),
            **run_figures(results, fits=view.fits(results), spec_type=view.spec_type(results),
                          titles=titles, keep=view.kept, highlight=view.selected,
                          color_by=view.color_by, regression=view.regression,
                          note=view.note())}
