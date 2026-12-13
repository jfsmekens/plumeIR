"""
A series' results as they accumulate: target columns, errors, ratios and
their backgrounds, and every fit.

:class:`SeriesResults` is fed one streamed result at a time
(``stream_run`` → :meth:`SeriesResults.add`), or built from a finished series'
table (:meth:`SeriesResults.from_table`) or results folder
(:meth:`SeriesResults.from_stored`).  It holds

* the target columns and their 1σ errors of every spectrum received, in input
  order whatever order they arrived in,
* the error correlation of each ratio whose two species are fitted in one
  window (from the fit covariance),
* the ambient background column of each gas, where it is known (layer
  geometry: a VMR over the path at the ambient P and T),
* the gas-ratio lines over the latest ``last`` spectra or over all
  (:func:`plumeIR.regression.fit_ratio`), and
* every spectrum's fits.

It imports no plotting module: the ratios of ``summary.txt`` come from
:meth:`final_ratios`, and any display (the command line's canvas, the
inspector, a GUI) reads the same object.  Columns come from
:class:`~plumeIR.retrieval.results.ResultsTable`, the same conversion that
writes the series' CSV, so a live run and the same series reloaded from
``results_long.csv`` give identical numbers.

Moved from ``plotting/state.py::SeriesState`` on 2026-12-09; the code of every number is unchanged.

The ratio lines follow v2's analysis canvas
(``plumeIR_v2_archive/plotting.py::updateAnalysisCanvas``, lines 330-393):
orthogonal distance regression (ODR) by default, Siegel repeated medians or
Theil-Sen; at least three points.  Two departures: failed fits are left out
(v2 kept whatever value a failed fit had), and ODR is weighted by both
columns' fit errors when every error is finite and positive.  ODR is solved
by York et al. (2004) (``plumeIR.regression.york_fit``), which minimises the
same objective as ``scipy.odr`` for a straight line.
"""

from __future__ import annotations

import logging
from collections.abc import Iterable, Sequence
from pathlib import Path

import numpy as np
import pandas as pd

from plumeIR.analysis.data import ambient_column
from plumeIR.config.objects import DUAL_ATM_SUFFIX, LayerGeometry, PlotConfig
from plumeIR.constants import POSSIBLE_AEROSOLS, POSSIBLE_GASES
from plumeIR.quantities import Quantity, QuantityError, QuantityTable, spectrum_times
from plumeIR.regression import (
    MAX_CORRELATION, RATIO_REGRESSIONS, RatioFit, fit_correlation, fit_ratio,
)
from plumeIR.retrieval.results import (
    COL_KIND, COL_PARAM, COL_SCD, COL_SCD_ERR, COL_SPECIES, COL_SPECTRUM,
    COL_SUCCESS, COL_WINDOW, ResultsTable,
)
from plumeIR.series.names import SUMMARY_NAME
from plumeIR.standards import BACKGROUND_VMR
from plumeIR.units import molec_cm2_to_g_m2

logger = logging.getLogger(__name__)


def column_targets(targets: Iterable[str]) -> list[str]:
    """Targets that are species with a column (not diagnostics like ``plume_temp``)."""
    species = set(POSSIBLE_GASES) | set(POSSIBLE_AEROSOLS)
    out: list[str] = []
    for t in targets:
        if t in species and t not in out:
            out.append(t)
    return out


def ratio_names(quantities: QuantityTable, pair: tuple[str, str],
                targets: Sequence[str] = ()) -> tuple[str, str]:
    """
    A ratio's two quantities in their canonical spelling.  One of ``targets``
    is taken as it is.

    Raises
    ------
    QuantityError
        For an unknown or ambiguous name, the time, or a quantity against
        itself.
    """
    y, x = (n if n in targets else quantities.resolve(n, ()).name for n in pair)
    if "time" in (y, x) or y == x:
        raise QuantityError(f"{':'.join(pair)} is not a ratio of two quantities")
    return y, x


def series_names(quantities: QuantityTable, names: Iterable[str],
                 targets: Sequence[str] = ()) -> list[str]:
    """
    Quantities of a time series in their canonical spelling; a name that
    several windows have gives each.  One of ``targets`` is taken as it is.

    Raises
    ------
    QuantityError
        For an unknown name, or the time.
    """
    out: list[str] = []
    for n in names:
        out += [n] if n in targets else [q.name for q in quantities.resolve_all(n, ())]
    if "time" in out:
        raise QuantityError("time is the axis of a time series, not one of its quantities")
    return list(dict.fromkeys(out))


class SeriesResults:
    """
    Accumulated results of a series.

    Parameters
    ----------
    targets : sequence of str
        Species whose columns are tracked, in display order.
    ratios : sequence of (str, str)
        ``(y, x)`` pairs whose error correlation is tracked and whose lines
        :meth:`final_ratios` gives.  Both species must be in ``targets``.
    regression : str
        One of ``RATIO_REGRESSIONS``: the default line of :meth:`ratio_fit`.
    n_spectra : int or None
        Spectra the run will fit, if known.
    windows, params, geometry
        The run's ``FitWindowConfig`` and ``ParameterSet`` per window label and
        its geometry, needed by :meth:`add` to turn fits into columns.  Not
        needed for :meth:`from_table`.  The geometry also places the ambient
        backgrounds (layer only).
    background : dict[str, float] or None
        Ambient VMR [ppmv] per gas, overriding ``standards.BACKGROUND_VMR``.
    rh : float or None
        Relative humidity [%] for the H2O background.
    dual : iterable of str or None
        Target gases fitted in both roles in their window, whose target is
        the plume part alone: background 0.  Found from ``windows`` when those
        are given; :meth:`from_table` finds them from the table.
    quantities : QuantityTable or None
        Every per-spectrum quantity of the series, by name; from ``windows``
        and ``params`` when ``None``, filled by :meth:`add`.
    dry_air : DryAirColumn or None
        For the Xgas of results added live (solar).

    Notes
    -----
    Spectra are kept in input order (``SpectrumFits.index``) whatever order
    they arrive in, so a parallel run's columns are the same as a serial
    run's once it completes.  The *newest* spectrum is the one that arrived
    last.
    """

    def __init__(
        self,
        targets: Sequence[str],
        ratios: Sequence[tuple[str, str]] = (),
        regression: str = "odr",
        n_spectra: int | None = None,
        windows: dict | None = None,
        params: dict | None = None,
        geometry=None,
        background: dict | None = None,
        rh: float | None = None,
        dual: Iterable[str] | None = None,
        quantities: QuantityTable | None = None,
        dry_air=None,
    ) -> None:
        self.targets: list[str] = column_targets(targets)
        missing = sorted({sp for pair in ratios for sp in pair} - set(self.targets))
        if missing:
            raise ValueError(f"Ratio species {missing} are not targets "
                             f"{self.targets}")
        if regression not in RATIO_REGRESSIONS:
            raise ValueError(f"Unknown ratio regression {regression!r}")
        self.ratios: list[tuple[str, str]] = [tuple(p) for p in ratios]
        self.regression = regression
        self.n_spectra = n_spectra
        self.window_labels: list[str] = list(windows) if windows else []

        self._windows = windows or {}
        self._params = params or {}
        self._geometries = {label: geometry for label in self._windows}
        self.geometry = geometry
        self.background_vmr: dict[str, float] = {**BACKGROUND_VMR, **(background or {})}
        self.rh = rh
        self.quantities = quantities if quantities is not None else QuantityTable.for_windows(
            self._windows, self._params, geometry)
        self._dry_air = dry_air
        self.dual: set[str] = set(dual or ()) | {
            g for w in self._windows.values() if w is not None
            for g in w.dual_gases if g in w.targets}

        #: Every stored fit of a finished series (``FitArchive``), or ``None``.
        self.archive = None
        #: Every spectrum acquired, in input order, including those skipped
        #: before fitting; ``None`` when every one acquired is fitted.  Pauses
        #: and line breaks are judged on it (``plumeIR.segments``).
        self.acquired_ids: list[str] | None = None
        #: The results folder written or read, or ``None``.
        self.results_dir = None
        #: The long results table of a finished series (``ResultsTable``), or ``None``.
        self.table: ResultsTable | None = None
        #: The config objects of a finished series (as ``build_from_raw``), or ``None``.
        self.config: dict | None = None
        #: The text of ``summary.txt``, or ``None``.
        self.summary: str | None = None
        #: The composition analysis (``SeriesAnalysis``) of ``run(..., analyse=True)``, or ``None``.
        self.analysis = None
        #: Window label → ``FitWindowConfig`` of a finished series.
        self.window_configs: dict = {}
        #: Each received spectrum's fits by window label, in arrival order (live).
        self._fits: list[dict] = []
        #: The newest fit of every window, by window label (live).
        self.latest_fits: dict = {}
        self.latest_spectrum = None          # Spectrum of the newest item
        self.latest_id: str | None = None    # its spectrum_id
        self.latest_position: int | None = None   # its input index

        self._order: list[int] = []
        self._ids: list[str] = []
        self._scd: dict[str, list[float]] = {sp: [] for sp in self.targets}
        self._err: dict[str, list[float]] = {sp: [] for sp in self.targets}
        self._is_aerosol: dict[str, bool] = {sp: sp in POSSIBLE_AEROSOLS
                                             for sp in self.targets}
        # Target window of each species, and the error correlation of each
        # ratio whose two species share one (from the fit covariance).
        self._window_of: dict[str, str] = {}
        self._rho: dict[tuple[str, str], list[float]] = {p: [] for p in self.ratios}
        self._sorted: tuple[int, np.ndarray] | None = None
        self._fit_cache: dict = {}
        self._quantity_cache: dict[str, tuple[int, Quantity]] = {}

    # ------------------------------------------------------------------
    # Construction
    # ------------------------------------------------------------------

    @classmethod
    def for_setup(cls, setup, plot: PlotConfig | None = None) -> "SeriesResults":
        """
        Empty results for a prepared run, to be fed with :meth:`add`.

        Parameters
        ----------
        setup : RunSetup
            From :func:`plumeIR.series.prepare.prepare_run`.
        plot : PlotConfig or None
            Ratio settings; ``setup.plot`` if ``None``.
        """
        plot = plot or setup.plot
        from plumeIR.series.folder import observation_table

        targets = [t for w in setup.windows.values() for t in w.targets]
        quantities = QuantityTable.for_windows(setup.windows, setup.params, setup.geometry)
        quantities.add_observations(observation_table(setup.spectra))
        report = setup.preprocess_report
        if report is not None and report.measured:
            quantities.add_preprocess(report.table)
        out = cls(targets, ratios=plot.ratios, regression=plot.regression,
                  n_spectra=setup.n_spectra, windows=setup.windows,
                  params=setup.params, geometry=setup.geometry,
                  background=plot.background, rh=plot.rh, quantities=quantities,
                  dry_air=setup.dry_air)
        # Every spectrum is loaded before the first fit, so a live run knows
        # them all (and their times) from the start.
        if report is not None and report.measured and COL_SPECTRUM in report.table:
            out.acquired_ids = report.table[COL_SPECTRUM].astype(str).tolist()
        else:
            from plumeIR.retrieval.run import spectrum_id
            out.acquired_ids = [spectrum_id(s) for s in setup.spectra]
        return out

    @classmethod
    def from_table(cls, table: ResultsTable, plot: PlotConfig | None = None,
                   geometry=None, quantities: QuantityTable | None = None) -> "SeriesResults":
        """
        The results of a finished series, from its results table.

        Fits (spectra and models) are not in a table, so no fits are held;
        the columns and ratios are complete.

        Parameters
        ----------
        table : ResultsTable
            E.g. ``ResultsTable.from_csv(results_dir / "results_long.csv")``.
            Rows are taken to be in input order, as ``collect_run`` writes them.
        plot : PlotConfig or None
            Ratio settings; no ratios if ``None``.
        geometry : optional
            The run's geometry, for the background columns (a table does not
            record the path length).  No backgrounds if ``None``.
        quantities : QuantityTable or None
            From the table alone if ``None``.
        """
        plot = plot or PlotConfig()
        rows = table.targets()
        targets = list(dict.fromkeys(rows[COL_SPECIES]))
        df = table.df
        dual = [sp for sp in targets
                if ((df[COL_PARAM] == sp + DUAL_ATM_SUFFIX)
                    & df[COL_WINDOW].isin(rows.loc[rows[COL_SPECIES] == sp,
                                                   COL_WINDOW])).any()]
        out = cls(targets, ratios=plot.ratios, regression=plot.regression,
                  geometry=geometry, background=plot.background, rh=plot.rh,
                  dual=dual,
                  quantities=(quantities if quantities is not None
                              else QuantityTable.from_table(table, geometry)))
        groups = rows.groupby(COL_SPECTRUM, sort=False)
        out.n_spectra = groups.ngroups
        for position, (sid, group) in enumerate(groups):
            out._add_rows(group, position, sid)
        return out

    @classmethod
    def from_stored(cls, stored, plot: PlotConfig | None = None) -> "SeriesResults":
        """
        The results of a finished series, from its reopened results folder.

        Columns and ratios as :meth:`from_table`, with the run's own ``*PLOT``
        settings and geometry (from its ``config.ini``), plus every stored fit
        (``fits.npz``) and the ratios' error correlations from their
        covariances.  Nothing is refitted.

        Parameters
        ----------
        stored : StoredResults
            From :func:`plumeIR.series.folder.read_results_folder`; without
            fits (``fits.npz``), no spectrum's fits are held.
        plot : PlotConfig or None
            Ratio settings to use instead of the run's own.
        """
        from plumeIR.series.folder import read_quantities

        cfg = stored.config
        out = cls.from_table(stored.table, plot or cfg.get("plot") or PlotConfig(),
                             geometry=cfg["geometry"],
                             quantities=read_quantities(stored))
        windows = {w.label: w for w in cfg["windows"]}
        labels = list(stored.fits.windows) if stored.fits is not None else list(windows)
        out.window_configs = {w: windows[w] for w in labels if w in windows}
        out.dual |= {g for w in out.window_configs.values()
                     for g in w.dual_gases if g in w.targets}
        out.window_labels = labels
        out.archive = stored.fits
        out.acquired_ids = stored.acquired
        out._read_correlations()
        out.results_dir = stored.results_dir
        out.table = stored.table
        out.config = cfg
        summary = Path(stored.results_dir) / SUMMARY_NAME
        out.summary = summary.read_text(encoding="utf-8") if summary.is_file() else None
        return out

    def _read_correlations(self) -> None:
        """Error correlations of the ratios, from the stored fits' covariances."""
        if self.archive is None or not self.archive.has_covariance:
            return
        for pair in self.ratios:
            (wy, y), (wx, x) = map(self._parameter, pair)
            if wy is not None and wy == wx and wy in self.archive.windows:
                try:
                    self._rho[pair] = list(self.archive.correlation(wy, y, x))
                except KeyError:      # not a fitted parameter
                    pass

    def _parameter(self, name: str) -> tuple[str | None, str]:
        """``(window, parameter)`` that a name stands for."""
        if name in self.targets:
            return self._window_of.get(name), name
        q = self.quantity(name)
        return q.window, q.name.removeprefix(f"{q.window}_")

    def track_ratios(self, pairs: Iterable[tuple[str, str]]) -> None:
        """
        Track these ``(y, x)`` pairs of a finished series instead: any
        quantities.

        Raises
        ------
        QuantityError
            As :func:`ratio_names`.
        """
        self.ratios = list(dict.fromkeys(
            ratio_names(self.quantities, p, self.targets) for p in pairs))
        self._rho = {p: [] for p in self.ratios}
        self._fit_cache.clear()
        self._read_correlations()

    def quantity(self, name: str) -> Quantity:
        """A quantity of the received spectra, in input order (cached)."""
        hit = self._quantity_cache.get(name)
        if hit is None or hit[0] != self.n_received:
            hit = (self.n_received, self.quantities.resolve(name, self.spectrum_ids))
            self._quantity_cache[name] = hit
        return hit[1]

    # ------------------------------------------------------------------
    # Feeding
    # ------------------------------------------------------------------

    def add(self, item) -> None:
        """
        Add one streamed result (a ``SpectrumFits``).

        Raises
        ------
        RuntimeError
            If the results were built without the run's windows and parameters
            (:meth:`from_table`).
        """
        if not self._windows:
            raise RuntimeError("These SeriesResults have no windows or parameters; "
                               "build them with SeriesResults.for_setup to add results")
        fits = list(item.fits)
        table = ResultsTable.from_fits(fits, self._windows, self._params,
                                       self._geometries, self._dry_air)
        self.quantities.add(table.df)
        rows = table.targets()
        sid = fits[0].spectrum_id if fits else str(item.index)
        by_window = {fr.window_label: fr for fr in fits}
        self._add_rows(rows, item.index, sid, by_window)
        self._fits.append(by_window)
        self.latest_fits.update(by_window)
        self.latest_spectrum = item.spectrum
        if item.n_spectra:
            self.n_spectra = item.n_spectra

    def _add_rows(self, rows: pd.DataFrame, position: int, sid: str,
                  fits: dict | None = None) -> None:
        """
        Record one spectrum's target rows; a failed fit records NaN.  With
        its fits (by window label), the error correlation of every ratio
        whose species share a window.
        """
        self._order.append(int(position))
        self._ids.append(str(sid))
        for sp in self.targets:
            sel = rows[rows[COL_SPECIES] == sp]
            if not sel.empty:
                self._window_of.setdefault(sp, str(sel[COL_WINDOW].iloc[0]))
            if sel.empty or not bool(sel[COL_SUCCESS].iloc[0]):
                self._scd[sp].append(np.nan)
                self._err[sp].append(np.nan)
                continue
            r = sel.iloc[0]
            self._scd[sp].append(float(r[COL_SCD]))
            self._err[sp].append(float(r[COL_SCD_ERR]))
            if r[COL_KIND] == "AERO_PLUME":
                self._is_aerosol[sp] = True
        for pair in self.ratios:
            w = self._shared_window(pair)
            fr = None if (w is None or fits is None) else fits.get(w)
            self._rho[pair].append(np.nan if fr is None else fit_correlation(fr, *pair))
        self.latest_id = str(sid)
        self.latest_position = int(position)

    def _shared_window(self, pair: tuple[str, str]) -> str | None:
        """The window both species of a ratio are fitted in, or ``None``."""
        wy, wx = self._window_of.get(pair[0]), self._window_of.get(pair[1])
        return wy if wy is not None and wy == wx else None

    # ------------------------------------------------------------------
    # Reading
    # ------------------------------------------------------------------

    @property
    def has_spectra(self) -> bool:
        """Whether fits (spectra, models) arrive: a live run, not a loaded table."""
        return bool(self._windows)

    @property
    def n_received(self) -> int:
        """Spectra received so far."""
        return len(self._order)

    @property
    def newest(self) -> int | None:
        """Input-order position (in :attr:`spectrum_ids`) of the spectrum that
        arrived last, or ``None`` before any."""
        if not self._order:
            return None
        return int(np.flatnonzero(self._sort() == len(self._order) - 1)[0])

    def fits(self, k: int) -> dict:
        """
        Every window's fit of the ``k``-th spectrum (input order), by label:
        ``StoredFit`` for a finished series, ``FitResult`` for a live one.

        Raises
        ------
        IndexError
            If ``k`` is out of range, or no fits are held (:meth:`from_table`).
        """
        if self.archive is not None:
            if not 0 <= k < len(self.archive):
                raise IndexError(f"spectrum {k} of {len(self.archive)}")
            return self.archive.fits(k)
        if not self._fits:
            raise IndexError("no fits are held (results built from a table)")
        return self._fits[int(self._sort()[k])]

    def spec_type(self, k: int):
        """
        ``SpectrumType`` of the ``k``-th spectrum (input order) of a finished
        series, from ``fits.npz``; ``None`` for a live series or an unknown
        type.
        """
        from plumeIR.spectra.spectrum import SpectrumType
        if self.archive is None:
            return None
        name = self.archive.spec_types[k]
        return SpectrumType[name] if name in SpectrumType.__members__ else None

    def is_aerosol(self, species: str) -> bool:
        """Whether ``species`` is an aerosol (column in g m⁻², not molec cm⁻²)."""
        if species in self.targets:
            return self._is_aerosol[species]
        return self.quantity(species).is_mass_column

    def is_column(self, name: str) -> bool:
        """Whether a quantity is a species' column."""
        return name in self.targets or self.quantity(name).species is not None

    def is_mass_ratio(self, pair: tuple[str, str]) -> bool:
        """A ratio involving an aerosol is taken in mass units (as v2)."""
        return all(map(self.is_column, pair)) and any(map(self.is_aerosol, pair))

    def _sort(self) -> np.ndarray:
        """Indices that put the received spectra in input order (cached)."""
        if self._sorted is None or self._sorted[0] != self.n_received:
            self._sorted = (self.n_received,
                            np.argsort(np.asarray(self._order), kind="stable"))
        return self._sorted[1]

    def _take(self, values: list[float], last: int | None) -> np.ndarray:
        arr = np.asarray(values, dtype=float)[self._sort()]
        return arr if last is None else arr[-last:]

    @property
    def spectrum_ids(self) -> list[str]:
        """Ids of the received spectra, in input order."""
        return [self._ids[i] for i in self._sort()]

    @property
    def positions(self) -> np.ndarray:
        """Input index (``SpectrumFits.index``) of each received spectrum, in
        input order."""
        return np.asarray(self._order, dtype=int)[self._sort()]

    def times(self, last: int | None = None) -> np.ndarray:
        """
        Time axis of the received spectra, in input order.

        ``datetime64`` when every spectrum id is a time stamp, else the
        1-based spectrum number.
        """
        ids = self.spectrum_ids
        if last is not None:
            ids = ids[-last:]
        t = spectrum_times(ids)
        if t is not None:
            return t
        order = np.asarray(self._order)[self._sort()] + 1
        return (order if last is None else order[-last:]).astype(float)

    def column(self, species: str, last: int | None = None,
               mass: bool = False) -> tuple[np.ndarray, np.ndarray]:
        """
        A target's column, or any other quantity, and its 1σ error, in input
        order.

        Parameters
        ----------
        species : str
            A target, or the name of a quantity.
        last : int or None
            Only the latest ``last`` spectra (in input order).
        mass : bool
            Gas columns in g m⁻² instead of molec cm⁻² (aerosols always g m⁻²).

        Returns
        -------
        (np.ndarray, np.ndarray)
            Column and error; NaN where the fit failed.
        """
        mass = mass and self.is_column(species) and not self.is_aerosol(species)
        if species in self.targets:
            scd = self._take(self._scd[species], last)
            err = self._take(self._err[species], last)
        else:
            q = self.quantity(species)
            part = slice(None if last is None else -last, None)
            scd = q.values[part]
            err = np.full(len(scd), np.nan) if q.errors is None else q.errors[part]
            species = q.species
        if mass:
            scd = molec_cm2_to_g_m2(scd, species)
            err = molec_cm2_to_g_m2(err, species)
        return scd, err

    def ratio_points(self, pair: tuple[str, str], last: int | None = None
                     ) -> tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
        """
        ``(x, y, sx, sy)`` of a ratio ``(y_species, x_species)``.

        Mass units when :meth:`is_mass_ratio`, otherwise molec cm⁻².
        """
        mass = self.is_mass_ratio(pair)
        y, sy = self.column(pair[0], last, mass)
        x, sx = self.column(pair[1], last, mass)
        return x, y, sx, sy

    def ratio_correlation(self, pair: tuple[str, str], last: int | None = None) -> np.ndarray:
        """
        Correlation of the errors of a ratio's two columns, in input order:
        from the fit covariance where both are fitted in one window, else 0.
        """
        rho = self._rho.get(tuple(pair))
        if rho is None or len(rho) != self.n_received:
            n = self.n_received if last is None else min(last, self.n_received)
            return np.zeros(n)
        r = np.nan_to_num(self._take(rho, last), nan=0.0)
        return np.clip(r, -MAX_CORRELATION, MAX_CORRELATION)

    def background_column(self, species: str, mass: bool = False) -> float:
        """
        Column the ambient air alone would give for ``species``, or NaN.

        The background VMR (``*PLOT background_<gas>``, else
        ``standards.BACKGROUND_VMR``; H2O from ``rh``) over the layer path at
        the ambient pressure and temperature.  NaN for gases without one, for
        aerosols, and outside the layer geometry (emission models its ambient
        gases as separate layers, so there is no single path).  Zero for a
        gas fitted in both roles (:attr:`dual`): its target is the plume part,
        the ambient part being a separate parameter.

        Parameters
        ----------
        species : str
        mass : bool
            In g m⁻² instead of molec cm⁻².
        """
        # One computation of the ambient column, shared with the composition
        # analysis.
        if not isinstance(self.geometry, LayerGeometry) or species in POSSIBLE_AEROSOLS \
                or species not in self.targets:
            return np.nan
        if species in self.dual:
            return 0.0
        column = ambient_column(species, self.geometry, self.background_vmr, self.rh)
        if not np.isfinite(column):
            return np.nan
        return float(molec_cm2_to_g_m2(column, species)) if mass else column

    def ratio_background(self, pair: tuple[str, str]) -> tuple[float, float]:
        """Background ``(x, y)`` columns of a ratio, in its units; NaN where unknown."""
        mass = self.is_mass_ratio(pair)
        return (self.background_column(pair[1], mass),
                self.background_column(pair[0], mass))

    def ratio_fit(self, pair: tuple[str, str], last: int | None = None,
                  regression: str | None = None,
                  keep: np.ndarray | None = None) -> RatioFit | None:
        """
        The line of one ratio, over the latest ``last`` spectra or all.

        Parameters
        ----------
        pair : (str, str)
            ``(y, x)``.
        last : int or None
            Only the latest ``last`` spectra (in input order).
        regression : str or None
            One of ``RATIO_REGRESSIONS``; :attr:`regression` if ``None``.
        keep : np.ndarray of bool or None
            Which spectra to use, in input order (all received spectra);
            every one if ``None``.

        Cached until the next spectrum arrives.
        """
        regression = regression or self.regression
        key = (tuple(pair), last, regression,
               None if keep is None else np.asarray(keep, dtype=bool).tobytes())
        hit = self._fit_cache.get(key)
        if hit is not None and hit[0] == self.n_received:
            return hit[1]
        x, y, sx, sy = self.ratio_points(pair, last)
        if keep is not None:
            x = np.where(np.asarray(keep, dtype=bool)[-len(x):], x, np.nan)
        fit = fit_ratio(x, y, sx, sy, regression, self.ratio_correlation(pair, last))
        self._fit_cache[key] = (self.n_received, fit)
        return fit

    def final_ratios(self, regression: str | None = None
                     ) -> dict[tuple[str, str], RatioFit | None]:
        """Every tracked ratio's line over all spectra received (``summary.txt``)."""
        return {pair: self.ratio_fit(pair, regression=regression) for pair in self.ratios}


def load_results(results_dir: str | Path, *, require_fits: bool = True) -> SeriesResults:
    """
    Reopen a finished series from its results folder.

    Nothing is refitted, no reference is built, and the files the config
    names (data, profile, solar atlas) need not exist any more: a folder opens
    on any machine.

    Parameters
    ----------
    results_dir : str or Path
        A folder written by :func:`plumeIR.run` or the command line.
    require_fits : bool
        ``False`` accepts a folder without ``fits.npz`` (written before
        2026-11-12): columns and ratios are complete, no spectrum's fits are
        held, and same-window error correlations are 0.

    Returns
    -------
    SeriesResults
        With :attr:`~SeriesResults.table`, :attr:`~SeriesResults.config`,
        :attr:`~SeriesResults.archive` (every stored fit),
        :attr:`~SeriesResults.summary` and :attr:`~SeriesResults.results_dir`.

    Raises
    ------
    ResultsFolderError
        If the folder is not a complete results folder, or its config no
        longer builds with this version of plumeIR.
    """
    from plumeIR.series.folder import read_results_folder

    return SeriesResults.from_stored(read_results_folder(results_dir,
                                                         require_fits=require_fits))
