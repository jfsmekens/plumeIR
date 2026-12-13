"""
The post-fit inspector: step through the fits, time series and
ratios of a finished series without refitting.

The layout is the command line's analysis canvas (``layouts/canvas.py``) in
its whole-series form, over a finished series' results reopened from its
results folder (:func:`plumeIR.load_results`, which reads ``fits.npz``) and a
:class:`~plumeIR.layouts.view_state.ViewState`.  Moving to another spectrum
replaces the view (:meth:`ViewState.select`) and redraws, so a GUI drives the
same pair with its own controls; this module only adds the command line's
keyboard and mouse bindings (decided with the developer, 2026-11-12):

    ← / →            previous / next spectrum
    PgUp / PgDn      10 spectra back / forward
    Home / End       first / last spectrum
    click            on the time series: the spectrum nearest in time;
                     on a ratio panel: the nearest point (within a few pixels)
    c / C            next / previous colour of the ratio points
                     (:meth:`ViewState.color_choices`)
    f                filter off / on (:meth:`ViewState.with_filter`); the spectra
                     it hides are faint, and the keys and clicks pass over them
    r                next regression of the ratios
    i                print the selected spectrum's results

Every other key keeps Matplotlib's meaning (``s`` save, Ctrl-F full screen,
``q`` quit, ``o`` / ``p`` zoom / pan).  Clicks are ignored while zoom or pan
is active.  Like the canvas, the window is the only part that uses
``pyplot``, and only when ``interactive``; off-screen, the inspector is a plain
``Figure`` that tests and scripts step through and save.
"""

from __future__ import annotations

import logging
from dataclasses import dataclass, replace
from pathlib import Path

import numpy as np

from plumeIR.plotting.style import ANNOTATION_SIZE, style_context
from plumeIR.config.objects import RATIO_REGRESSIONS, EmissionGeometry, SolarGeometry
from plumeIR.exceptions import ConfigError, PlumeIRError
from plumeIR.labels import plain
from plumeIR.layouts.canvas import AnalysisCanvas, RatioPanel, TimeSeriesPanel
from plumeIR.plotting.fit import window_titles
from plumeIR.layouts.view_state import ViewState
from plumeIR.series.results import SeriesResults, load_results, ratio_names, series_names
from plumeIR.quantities import QuantityTable, split_pair
from plumeIR.selection import Condition

logger = logging.getLogger(__name__)

#: Keys that move the selection, and by how much.
STEPS = {"right": 1, "left": -1, "pagedown": 10, "pageup": -10}

#: A click on a ratio panel selects the nearest point within this distance [px].
PICK_RADIUS_PX = 15.0

_HELP = ("←/→ spectrum   PgUp/PgDn ±10   Home/End   click a point\n"
         "c colour   f filter   r regression   i values")


def geometry_label(geometry) -> str:
    """Corner label of the canvas: the geometry's name, as the live canvas."""
    if isinstance(geometry, EmissionGeometry):
        return "emission"
    if isinstance(geometry, SolarGeometry):
        return "solar"
    return "layer"


@dataclass(frozen=True)
class InspectOptions:
    """
    What the inspector shows, in place of the run's own ``*PLOT`` settings.

    Attributes
    ----------
    color_by : str or None
        Colour of the ratio points; ``'none'`` for one colour.
    ratios : tuple of str
        Pairs ``'Y:X'`` of any quantities; the run's own if empty.
    series : tuple of str
        Quantities of the time series; the targets if empty.
    regression : str or None
        One of ``RATIO_REGRESSIONS``.
    where, start, stop
        The filter (``plumeIR.selection.select_spectra``).
    """
    color_by:   str | None = None
    ratios:     tuple[str, ...] = ()
    series:     tuple[str, ...] = ()
    regression: str | None = None
    where:      tuple[str, ...] = ()
    start:      str | None = None
    stop:       str | None = None

    def check(self, quantities: QuantityTable) -> None:
        """
        Check the names before a run, which has no values yet.

        Raises
        ------
        ConfigError
            Naming the flag.
        """
        targets = quantities.targets
        flag = "--color-by"
        try:
            if self.color_by is not None and self.color_by.lower() != "none":
                quantities.canonical(self.color_by)
            flag = "--ratios"
            for pair in self.ratios:
                ratio_names(quantities, split_pair(pair), targets)
            flag = "--series"
            series_names(quantities, self.series, targets)
            flag = "--where"
            for condition in self.where:
                quantities.resolve(Condition.parse(condition).name, ())
        except PlumeIRError as exc:
            raise ConfigError(f"{flag}: {exc}") from exc

    def apply(self, results: SeriesResults, view: ViewState) -> ViewState:
        """
        Apply them to a finished series: the ratios are tracked by the
        results (``SeriesResults.track_ratios``), the rest is the view
        returned.

        Raises
        ------
        QuantityError, SelectionError
        """
        if self.color_by is not None:
            view = view.with_color(results, None if self.color_by.lower() == "none"
                                   else self.color_by)
        if self.ratios:
            results.track_ratios(map(split_pair, self.ratios))
        if self.series:
            view = view.with_series(results, self.series)
        if self.regression is not None:
            view = replace(view, regression=self.regression)
        if self.where or self.start is not None or self.stop is not None:
            view = view.with_filter(results, self.where, self.start, self.stop)
        return view


class Inspector:
    """
    The analysis canvas of a finished series, one selected spectrum at a time.

    Parameters
    ----------
    results : SeriesResults
        A finished series' results holding its stored fits
        (:func:`plumeIR.load_results`).
    view : ViewState or None
        What to show; :meth:`ViewState.for_finished` if ``None``.
    titles : dict or None
        Fit-panel title per window; from ``results.window_configs`` if ``None``.
    label : str or None
        Corner label; the geometry's name if ``None``.
    interactive : bool
        Open a window (pyplot) and bind keys and clicks; ``False`` builds an
        off-screen figure, stepped with :meth:`show` / :meth:`step`.

    Raises
    ------
    ValueError
        If the results hold no stored fits.
    """

    def __init__(self, results: SeriesResults, view: ViewState | None = None,
                 titles: dict | None = None, label: str | None = None,
                 interactive: bool = True) -> None:
        if results.archive is None:
            raise ValueError("The inspector needs a series' stored fits: reopen it "
                             "with plumeIR.load_results")
        self.results = results
        self.view = view if view is not None else ViewState.for_finished(results)
        self._choices: list = []
        if titles is None:
            titles = window_titles(results.window_configs)
        if label is None:
            label = geometry_label(results.geometry)
        if self.view.selected is None:
            self.view = self.view.select(results, 0)
        self._leave_hidden()
        self.canvas = AnalysisCanvas(results, self.view, titles, label=label,
                                     interactive=interactive, live=False)
        fig = self.canvas.fig
        with style_context():
            fig.text(0.995, 0.995, _HELP, ha="right", va="top",
                     fontsize=ANNOTATION_SIZE, color="0.35")
        if interactive:
            # Matplotlib binds ←/→ and Home to view history; take those keys
            # and hand every other one back to its handler.
            manager = fig.canvas.manager
            handler_id = getattr(manager, "key_press_handler_id", None)
            if handler_id is not None:
                fig.canvas.mpl_disconnect(handler_id)
            fig.canvas.mpl_connect("key_press_event", self._on_key)
            fig.canvas.mpl_connect("button_press_event", self._on_click)
        self.canvas.update(results, self.view)

    @classmethod
    def from_results_dir(cls, results_dir: str | Path, interactive: bool = True,
                         options: InspectOptions = InspectOptions()) -> "Inspector":
        """
        Reopen a results folder (:func:`plumeIR.load_results`) and inspect it.

        ``options`` replace the run's own ``*PLOT`` settings.
        """
        results = load_results(results_dir)
        view = options.apply(results, ViewState.for_finished(results))
        return cls(results, view, interactive=interactive)

    @property
    def n_spectra(self) -> int:
        return len(self.results.archive)

    # ------------------------------------------------------------------
    # Moving
    # ------------------------------------------------------------------

    def show(self, k: int) -> int:
        """Select the ``k``-th spectrum (input order, clipped) and redraw."""
        self.view = self.view.select(self.results, k)
        self.canvas.update(self.results, self.view)
        return self.view.selected

    def step(self, delta: int) -> int:
        """Move the selection by ``delta`` of the spectra shown and redraw."""
        shown = self._shown()
        k = int(np.searchsorted(shown, self.view.selected)) + delta
        return self.show(int(shown[np.clip(k, 0, len(shown) - 1)]))

    def _shown(self) -> np.ndarray:
        """Indices of the spectra the filter keeps."""
        kept = self.view.kept
        return np.arange(self.n_spectra) if kept is None else np.flatnonzero(kept)

    def _leave_hidden(self) -> None:
        """Select the nearest spectrum shown if the selected one is hidden."""
        shown = self._shown()
        if len(shown):
            k = int(shown[np.argmin(np.abs(shown - self.view.selected))])
            self.view = self.view.select(self.results, k)

    def toggle_filter(self) -> bool:
        """Turn the filter off or on and redraw; returns whether it is on."""
        if self.view.selection is None:
            logger.info("No filter to turn on: give one with --where, e.g. "
                        "--where 'FIT0_R2>0.9', or --from and --to")
            return False
        self.view = self.view.toggle_filter()
        self._leave_hidden()
        self.canvas.update(self.results, self.view)
        return self.view.filter_on

    def cycle_regression(self) -> str:
        """Regress the ratios by the next method and redraw; returns it."""
        k = RATIO_REGRESSIONS.index(self.view.regression)
        self.view = replace(self.view, regression=RATIO_REGRESSIONS[(k + 1)
                                                                   % len(RATIO_REGRESSIONS)])
        self.canvas.update(self.results, self.view)
        return self.view.regression

    def describe_selected(self) -> list[str]:
        """The selected spectrum's results, one line per quantity."""
        sid = self.view.spectrum_id(self.results)
        found = self.results.quantities.catalogue([sid])
        width = max((len(q.name) for q in found), default=0)
        lines = [f"Spectrum {self.view.selected + 1} of {self.n_spectra}: {sid}"]
        for q in found:
            err = ("" if q.errors is None or not np.isfinite(q.errors[0])
                   else f" ± {q.errors[0]:.2g}")
            lines.append(f"  {q.name:<{width}}  {q.values[0]:.5g}{err} {plain(q.unit)}".rstrip())
        lines += [f"  {w}: fit failed, so no parameters"
                  for w, fr in self.view.fits(self.results).items() if not fr.success]
        return lines

    def cycle_color(self, step: int = 1) -> str | None:
        """
        Colour the ratio points by the next choice (``step`` −1: the previous)
        and redraw; returns it.
        """
        # Kept once made, so that a colour given by name comes round again.
        choices = self._choices
        if self.view.color_by not in choices:
            choices = self._choices = self.view.color_choices(self.results)
        k = choices.index(self.view.color_by)
        self.view = self.view.with_color(self.results, choices[(k + step) % len(choices)])
        self.canvas.update(self.results, self.view)
        return self.view.color_by

    def _on_key(self, event) -> None:
        key = event.key
        if key in STEPS:
            self.step(STEPS[key])
        elif key == "home":
            self.show(int(self._shown()[0]))
        elif key == "end":
            self.show(int(self._shown()[-1]))
        elif key == "f":
            self.toggle_filter()
        elif key == "r":
            if self.results.ratios:
                self.cycle_regression()
        elif key == "i":
            for line in self.describe_selected():
                logger.info("%s", line)
        elif key in ("c", "C") and self.results.ratios:
            self.cycle_color(1 if key == "c" else -1)
        else:
            from matplotlib.backend_bases import key_press_handler
            key_press_handler(event, event.canvas, getattr(event.canvas, "toolbar", None))

    def spectrum_at(self, ax, x: float, y: float) -> int | None:
        """
        The spectrum a click at data coordinates ``(x, y)`` in ``ax`` points to.

        Returns
        -------
        int or None
            Input-order index, or ``None`` when ``ax`` is not a time series or
            ratio panel, or no ratio point lies within :data:`PICK_RADIUS_PX`.
        """
        for panel in self.canvas.panels:
            if panel.ax is not ax:
                continue
            if isinstance(panel, TimeSeriesPanel):
                times = self.results.times()
                if np.issubdtype(times.dtype, np.datetime64):
                    import matplotlib.dates as mdates
                    x = np.datetime64(mdates.num2date(x).replace(tzinfo=None), "ns")
                return self.view.nearest(self.results, x)
            if isinstance(panel, RatioPanel):
                px, py, _, _ = self.results.ratio_points(panel.pair)
                pts = ax.transData.transform(np.column_stack([px, py]))
                click = ax.transData.transform([[x, y]])[0]
                d = np.hypot(*(pts - click).T)
                if self.view.kept is not None:
                    d = np.where(self.view.kept, d, np.nan)
                if not np.any(np.isfinite(d)):
                    return None
                k = int(np.nanargmin(d))
                return k if d[k] <= PICK_RADIUS_PX else None
        return None

    def _on_click(self, event) -> None:
        if event.button != 1 or event.inaxes is None or event.xdata is None:
            return
        toolbar = getattr(event.canvas, "toolbar", None)
        if toolbar is not None and getattr(toolbar, "mode", ""):
            return                         # zooming or panning
        k = self.spectrum_at(event.inaxes, event.xdata, event.ydata)
        if k is not None:
            self.show(k)

    # ------------------------------------------------------------------
    # Window
    # ------------------------------------------------------------------

    def save(self, path: Path, dpi: int | None = None) -> Path:
        """Write the canvas as it stands."""
        return self.canvas.save(path, dpi=dpi)

    def hold(self) -> None:
        """Keep the window open until the user closes it (blocks)."""
        self.canvas.hold()

    def close(self) -> None:
        self.canvas.close()
