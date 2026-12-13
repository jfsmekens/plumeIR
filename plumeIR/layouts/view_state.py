"""
What a layout shows of a series: a frozen :class:`ViewState`, replaced on
every change, beside the series' results.

The numbers (columns, errors, ratio lines, the newest fits) are
:class:`plumeIR.series.results.SeriesResults`, which a run feeds; the view
holds only the choices of what to show of them: the scroll window of the live
ratio lines, the regression and colour of the ratios, the quantities of the
time series, a filter of the spectra, and the spectrum selected for
inspection.  A layout keeps one ``(results, view)`` pair and replaces the
view (``dataclasses.replace`` or the ``with_*`` methods) when the user
changes something; a GUI drives the same pair with its own controls.

Replaces ``plotting/state.py::SeriesState``, a subclass of the results that
held the view choices as mutable attributes (until 2026-12-12).
"""

from __future__ import annotations

import logging
from collections.abc import Iterable, Sequence
from dataclasses import dataclass, replace

import numpy as np

from plumeIR.config.objects import RATIO_REGRESSIONS, PlotConfig, SolarGeometry
from plumeIR.plotting.coloring import PointColors
from plumeIR.plotting.ratio import ratio_colors
from plumeIR.quantities import QuantityError
from plumeIR.selection import Selection, select_spectra
from plumeIR.series.results import SeriesResults, series_names

logger = logging.getLogger(__name__)


def _canonical_color(results: SeriesResults, choice: str | None) -> str | None:
    """
    ``choice`` in its canonical spelling; the sun fraction of a series that
    is not solar is refused with a warning.

    Raises
    ------
    QuantityError
        If it is not a quantity of the series.
    """
    if choice is not None and str(choice).lower() in ("visible", "sun_fraction") \
            and not isinstance(results.geometry, SolarGeometry):
        logger.warning("color_by : %s needs a solar series: ignored", choice)
        return None
    return None if choice is None else results.quantities.canonical(choice)


@dataclass(frozen=True)
class ViewState:
    """
    What a layout shows of a series' results.

    Attributes
    ----------
    scroll : int
        Number of latest spectra regressed while live.
    regression : str
        Line of the ratios, one of ``RATIO_REGRESSIONS``.
    color_by : str or None
        Colour of the ratio points: a quantity's canonical name
        (``plumeIR.quantities``), ``'species'`` (the y species' own colour),
        or ``None`` for one fixed colour.  Set through :meth:`with_color`.
    series : tuple of str
        Quantities of the time series.
    selection : Selection or None
        A filter of the spectra (:meth:`with_filter`).
    filter_on : bool
        Whether the filter applies.
    selected : int or None
        Input-order index of the spectrum highlighted while inspecting.
    shown : int or None
        Input-order index of the spectrum whose stored fits are shown (a
        finished series); ``None`` shows the newest fits a run received.
        It stays when the highlight is cleared (:meth:`deselect`).
    """
    scroll:     int = 200
    regression: str = "odr"
    color_by:   str | None = None
    series:     tuple[str, ...] = ()
    selection:  Selection | None = None
    filter_on:  bool = False
    selected:   int | None = None
    shown:      int | None = None

    def __post_init__(self) -> None:
        if self.regression not in RATIO_REGRESSIONS:
            raise ValueError(f"Unknown ratio regression {self.regression!r}")

    # ------------------------------------------------------------------
    # Construction
    # ------------------------------------------------------------------

    @classmethod
    def for_run(cls, results: SeriesResults, plot: PlotConfig | None = None) -> "ViewState":
        """
        The view of a live run: the ``*PLOT`` scroll and colour, the targets
        in the time series.

        Raises
        ------
        QuantityError
            If ``plot.color_by`` is not a quantity of the series.
        """
        plot = plot or PlotConfig()
        return cls(scroll=int(plot.scroll), regression=results.regression,
                   color_by=_canonical_color(results, plot.color_by),
                   series=tuple(results.targets))

    @classmethod
    def for_finished(cls, results: SeriesResults, plot: PlotConfig | None = None
                     ) -> "ViewState":
        """
        The view of a finished series: as :meth:`for_run`, except that a
        colour the series cannot give is dropped with a warning (a quantity
        never measured is not worth the plots), and with stored fits the
        first spectrum is selected.
        """
        plot = plot or PlotConfig()
        try:
            color = _canonical_color(results, plot.color_by)
        except QuantityError as exc:
            logger.warning("*PLOT color_by: %s", exc)
            color = None
        view = cls(scroll=int(plot.scroll), regression=results.regression,
                   color_by=color, series=tuple(results.targets))
        if results.archive is not None and len(results.archive):
            view = view.select(results, 0)
        return view

    # ------------------------------------------------------------------
    # Changes (each returns a new view)
    # ------------------------------------------------------------------

    def with_color(self, results: SeriesResults, choice: str | None) -> "ViewState":
        """
        Colour the ratio points by ``choice``, in any spelling.

        Raises
        ------
        QuantityError
            If it is not a quantity of the series.
        """
        return replace(self, color_by=_canonical_color(results, choice))

    def with_series(self, results: SeriesResults, names: Iterable[str]) -> "ViewState":
        """
        Show these quantities in the time series.

        Raises
        ------
        QuantityError
            As :func:`~plumeIR.series.results.series_names`.
        """
        return replace(self, series=tuple(series_names(results.quantities, names,
                                                       results.targets)))

    def with_filter(self, results: SeriesResults, where: Sequence[str] = (),
                    start: str | None = None, stop: str | None = None) -> "ViewState":
        """
        Show and regress only some spectra (``plumeIR.selection.select_spectra``),
        the filter on; :meth:`toggle_filter` turns it off and on again.

        Raises
        ------
        SelectionError, QuantityError
        """
        return replace(self, selection=select_spectra(results.quantities, results.spectrum_ids,
                                                      where, start, stop),
                       filter_on=True)

    def toggle_filter(self) -> "ViewState":
        """The filter off if on, on if off (nothing without one)."""
        if self.selection is None:
            return self
        return replace(self, filter_on=not self.filter_on)

    def select(self, results: SeriesResults, k: int) -> "ViewState":
        """
        Highlight the ``k``-th spectrum (input order, clipped to the stored
        ones) and show its stored fits.

        Raises
        ------
        RuntimeError
            If the results hold no stored fits.
        """
        if results.archive is None:
            raise RuntimeError("These results hold no stored fits; reopen the series "
                               "with plumeIR.load_results to select spectra")
        k = int(np.clip(k, 0, len(results.archive) - 1))
        return replace(self, selected=k, shown=k)

    def deselect(self) -> "ViewState":
        """Highlight no spectrum; the fits shown stay the last selected one's."""
        return replace(self, selected=None)

    # ------------------------------------------------------------------
    # Reading
    # ------------------------------------------------------------------

    @property
    def kept(self) -> np.ndarray | None:
        """Which spectra the filter keeps, in input order; ``None`` while it is off."""
        return self.selection.keep if self.filter_on and self.selection is not None else None

    def note(self) -> str:
        """The filter's description while it is on, else ``''``."""
        return "" if self.kept is None else self.selection.describe()

    def fits(self, results: SeriesResults) -> dict:
        """The fits shown, by window: the selected spectrum's or the newest."""
        if self.shown is not None and results.archive is not None:
            return results.archive.fits(self.shown)
        return results.latest_fits

    def spectrum_id(self, results: SeriesResults) -> str | None:
        """Id of the spectrum whose fits are shown."""
        if self.shown is not None and results.archive is not None:
            return results.archive.spectrum_ids[self.shown]
        return results.latest_id

    def spec_type(self, results: SeriesResults):
        """``SpectrumType`` of the spectrum whose fits are shown, or ``None``."""
        if self.shown is not None and results.archive is not None:
            return results.spec_type(self.shown)
        return getattr(results.latest_spectrum, "spec_type", None)

    def nearest(self, results: SeriesResults, t) -> int:
        """
        Input-order index of the spectrum nearest in time (or number) to
        ``t``, of those the filter keeps.

        Parameters
        ----------
        results : SeriesResults
        t : float or numpy.datetime64
            On the axis of ``results.times()``.
        """
        times = results.times()
        if np.issubdtype(times.dtype, np.datetime64):
            d = np.abs((times - np.datetime64(t, "ns")).astype("int64").astype(float))
        else:
            d = np.abs(times - float(t))
        if self.kept is not None:
            d = np.where(self.kept, d, np.inf)
        return int(np.argmin(d))

    def color_choices(self, results: SeriesResults) -> list[str | None]:
        """
        Colours to step through: none, the usual ones with values
        (``QuantityTable.color_choices``), and the current one.
        """
        out = [None, *results.quantities.color_choices(results.spectrum_ids)]
        if self.color_by not in out:
            out.insert(1, self.color_by)
        return out

    def point_colors(self, results: SeriesResults) -> PointColors | None:
        """
        Colours of the received spectra in input order, the same for every
        ratio; ``None`` when :attr:`color_by` is not a quantity, or no
        spectrum has a value.  Hidden spectra do not set the scale.
        """
        return ratio_colors(results, self.color_by, self.kept)
