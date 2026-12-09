"""
Series state: the numbers a live display shows, with no drawing.

A :class:`SeriesState` is fed one streamed result at a time
(``pipeline.stream_run`` → :meth:`SeriesState.add`), a finished series' table
(:meth:`SeriesState.from_table`), or a results folder
(:meth:`SeriesState.from_results_dir`, which also holds every stored fit, so
:meth:`SeriesState.select` can show any spectrum: the inspector), and holds

* the latest fit per window (measured and model spectra, R²), or the
  selected spectrum's when inspecting,
* the target columns of every spectrum received, in input order,
* the gas-ratio regressions over the latest ``scroll`` spectra or over all,
* the ambient background column of each gas, where it is known (layer
  geometry: a VMR over the path at the ambient P and T).

It imports no matplotlib.  The panels (``plotting/panels.py``) read it, and so
does any other client (the command line, a GUI), so all show the same slopes.
Columns come from :class:`~plumeIR.retrieval.results.ResultsTable`, the same
conversion that writes the run's CSV, so a live run and the same series reloaded
from ``results_long.csv`` give identical numbers.

The ratio regressions follow v2's analysis canvas
(``plumeIR_v2_archive/plotting.py::updateAnalysisCanvas``, lines 330-393):
Siegel repeated medians by default, Theil-Sen, or orthogonal distance
regression; at least three points.  Two departures: failed fits are left out
(v2 kept whatever value a failed fit had), and ODR is weighted by both
columns' fit errors when every error is finite and positive.  ODR is solved
by York et al. (2004) (``plumeIR.regression.york_fit``), which minimises the
same objective as ``scipy.odr`` for a straight line; ``scipy.odr`` is removed
in SciPy 1.19.
"""

from __future__ import annotations

import logging
from collections.abc import Iterable, Sequence
from dataclasses import replace
from pathlib import Path

import numpy as np
import pandas as pd

from plumeIR.config.objects import (
    DUAL_ATM_SUFFIX, RATIO_REGRESSIONS, LayerGeometry, PlotConfig,
    SolarGeometry,
)
from plumeIR.constants import POSSIBLE_AEROSOLS, POSSIBLE_GASES
from plumeIR.quantities import Quantity, QuantityError, QuantityTable, spectrum_times
from plumeIR.retrieval.results import (
    COL_KIND, COL_PARAM, COL_SCD, COL_SCD_ERR, COL_SPECIES, COL_SPECTRUM,
    COL_SUCCESS, COL_WINDOW, ResultsTable,
)
from plumeIR.spectra.spectrum import SpectrumType
from plumeIR.analysis.data import ambient_column
from plumeIR.plotting.coloring import PointColors, point_colors
from plumeIR.plotting.ratio_fit import MAX_CORRELATION, RatioFit, fit_correlation, fit_ratio
from plumeIR.selection import Selection, select_spectra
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


class SeriesState:
    """
    Accumulated results of a series, as a live display needs them.

    Parameters
    ----------
    targets : sequence of str
        Species whose columns are tracked, in display order.
    ratios : sequence of (str, str)
        ``(y, x)`` pairs to regress.  Both species must be in ``targets``.
    scroll : int
        Number of latest spectra regressed while live.
    regression : str
        One of ``RATIO_REGRESSIONS``.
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
        Target gases fitted in both roles in their window (14b), whose target
        is the plume part alone: background 0.  Found from ``windows`` when
        those are given; :meth:`from_table` finds them from the table.
    color_by : str or None
        Colour of the ratio points (:attr:`color_by`).
    quantities : QuantityTable or None
        Every per-spectrum quantity of the series, by name; from ``windows``
        and ``params`` when ``None``, filled by :meth:`add`.
    dry_air : DryAirColumn or None
        For the Xgas of results added live (solar).

    Notes
    -----
    Spectra are kept in input order (``SpectrumFits.index``) whatever order
    they arrive in, so a parallel run's series and scroll window are the same
    as a serial run's once it completes.  The *newest* point is the one that
    arrived last.
    """

    def __init__(
        self,
        targets: Sequence[str],
        ratios: Sequence[tuple[str, str]] = (),
        scroll: int = 200,
        regression: str = "siegel",
        n_spectra: int | None = None,
        windows: dict | None = None,
        params: dict | None = None,
        geometry=None,
        background: dict | None = None,
        rh: float | None = None,
        dual: Iterable[str] | None = None,
        color_by: str | None = None,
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
        self.scroll = int(scroll)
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
        self.color_by = color_by
        self.dual: set[str] = set(dual or ()) | {
            g for w in self._windows.values() if w is not None
            for g in w.dual_gases if g in w.targets}

        self.latest_fits: dict = {}          # window label → FitResult
        self.latest_spectrum = None          # Spectrum of the newest item
        self.latest_id: str | None = None    # its spectrum_id
        self.latest_position: int | None = None   # its input index

        #: Quantities of the time series panel.
        self.series: list[str] = list(self.targets)
        #: The spectra to show (:meth:`set_filter`), and whether that is on.
        self.selection: Selection | None = None
        self.filter_on = False

        # Inspection (from_results_dir): every stored fit, and the spectrum shown.
        self.archive = None                  # output.FitArchive
        self.results_dir: Path | None = None     # the folder it was read from
        self.window_configs: dict = {}       # label → FitWindowConfig, for titles
        self.selected: int | None = None     # input-order index shown
        self._spec_type = None               # SpectrumType of the selected one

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
    def for_run(cls, setup, plot: PlotConfig | None = None) -> "SeriesState":
        """
        An empty state for a prepared run, to be fed with :meth:`add`.

        Parameters
        ----------
        setup : RunSetup
            From ``pipeline.prepare_run``.
        plot : PlotConfig or None
            Ratio settings; ``setup.plot`` if ``None``.
        """
        plot = plot or setup.plot
        from plumeIR.output import observation_table

        targets = [t for w in setup.windows.values() for t in w.targets]
        quantities = QuantityTable.for_windows(setup.windows, setup.params, setup.geometry)
        quantities.add_observations(observation_table(setup.spectra))
        report = setup.preprocess_report
        if report is not None and report.measured:
            quantities.add_preprocess(report.table)
        return cls(targets, ratios=plot.ratios, scroll=plot.scroll,
                   regression=plot.regression, n_spectra=setup.n_spectra,
                   windows=setup.windows, params=setup.params,
                   geometry=setup.geometry, background=plot.background,
                   rh=plot.rh, color_by=plot.color_by, quantities=quantities,
                   dry_air=setup.dry_air)

    @classmethod
    def from_table(cls, table: ResultsTable, plot: PlotConfig | None = None,
                   geometry=None, quantities: QuantityTable | None = None) -> "SeriesState":
        """
        The state of a finished series, from its results table.

        Fits (spectra and models) are not in a table, so ``latest_fits`` stays
        empty; the columns and ratios are complete.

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
        state = cls(targets, ratios=plot.ratios, scroll=plot.scroll,
                    regression=plot.regression, geometry=geometry,
                    background=plot.background, rh=plot.rh, dual=dual,
                    quantities=(quantities if quantities is not None
                                else QuantityTable.from_table(table, geometry)))
        try:
            state.color_by = plot.color_by
        except QuantityError as exc:       # e.g. never measured: not worth the plots
            logger.warning("*PLOT color_by: %s", exc)
        groups = rows.groupby(COL_SPECTRUM, sort=False)
        state.n_spectra = groups.ngroups
        for position, (sid, group) in enumerate(groups):
            state._add_rows(group, position, sid)
        return state

    @classmethod
    def from_results_dir(cls, results_dir: str | Path, plot: PlotConfig | None = None
                     ) -> "SeriesState":
        """
        The state of a finished series, from its results folder, ready to inspect.

        Columns and ratios as :meth:`from_table`, with the run's own ``*PLOT``
        settings and geometry (from its ``config.ini``), plus every stored fit
        (``fits.npz``).  The first spectrum is selected; :meth:`select` moves
        to another.  Nothing is refitted.

        Parameters
        ----------
        results_dir : str or Path
            A folder written by a run (``plumeIR.output``).
        plot : PlotConfig or None
            Ratio settings to use instead of the run's own.

        Raises
        ------
        ResultsFolderError
            If the folder cannot be reopened, e.g. it has no ``fits.npz``
            (``plumeIR.output.load_results``).
        """
        from plumeIR.output import load_results

        stored = load_results(results_dir)
        cfg = stored.config
        state = cls.from_table(stored.table, plot or cfg.get("plot") or PlotConfig(),
                               geometry=cfg["geometry"],
                               quantities=QuantityTable.from_results(stored))
        windows = {w.label: w for w in cfg["windows"]}
        state.window_configs = {w: windows[w] for w in stored.fits.windows
                                if w in windows}
        state.dual |= {g for w in state.window_configs.values()
                       for g in w.dual_gases if g in w.targets}
        state.window_labels = list(stored.fits.windows)
        state.archive = stored.fits
        state._read_correlations()
        state.results_dir = stored.results_dir
        if len(stored.fits):
            state.select(0)
        return state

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

    # ------------------------------------------------------------------
    # What is shown of a finished series
    # ------------------------------------------------------------------

    def set_ratios(self, pairs: Iterable[tuple[str, str]]) -> None:
        """
        Show these ``(y, x)`` pairs of a finished series: any quantities.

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

    def set_series(self, names: Iterable[str]) -> None:
        """
        Show these quantities of a finished series in the time series panel.

        Raises
        ------
        QuantityError
            As :func:`series_names`.
        """
        self.series = series_names(self.quantities, names, self.targets)

    def set_filter(self, where: Sequence[str] = (), start: str | None = None,
                   stop: str | None = None) -> None:
        """
        Show and regress only some spectra of a finished series
        (``plumeIR.selection.select_spectra``); :attr:`filter_on` turns it off
        and on again.

        Raises
        ------
        SelectionError, QuantityError
        """
        self.selection = select_spectra(self.quantities, self.spectrum_ids, where, start, stop)
        self.filter_on = True
        self._fit_cache.clear()

    @property
    def kept(self) -> np.ndarray | None:
        """Which spectra the filter keeps, in input order; ``None`` while it is off."""
        return self.selection.keep if self.filter_on and self.selection is not None else None

    def quantity(self, name: str) -> Quantity:
        """A quantity of the received spectra, in input order (cached)."""
        hit = self._quantity_cache.get(name)
        if hit is None or hit[0] != self.n_received:
            hit = (self.n_received, self.quantities.resolve(name, self.spectrum_ids))
            self._quantity_cache[name] = hit
        return hit[1]

    # ------------------------------------------------------------------
    # Inspection
    # ------------------------------------------------------------------

    @property
    def can_select(self) -> bool:
        """Whether every spectrum's fits are held (:meth:`from_results_dir`)."""
        return self.archive is not None

    def select(self, k: int) -> int:
        """
        Show the ``k``-th spectrum (input order): its fits become
        :attr:`latest_fits`, and it is the highlighted ratio point.

        Parameters
        ----------
        k : int
            Clipped to ``0 … n_received-1``.

        Returns
        -------
        int
            The index selected.

        Raises
        ------
        RuntimeError
            If the state holds no stored fits.
        """
        if self.archive is None:
            raise RuntimeError("This SeriesState holds no stored fits; build it "
                               "with SeriesState.from_results_dir to select spectra")
        k = int(np.clip(k, 0, len(self.archive) - 1))
        self.selected = k
        self.latest_fits = self.archive.fits(k)
        self.latest_id = self.archive.spectrum_ids[k]
        self.latest_position = int(self.archive.spectrum_index[k])
        name = self.archive.spec_types[k]
        self._spec_type = SpectrumType[name] if name in SpectrumType.__members__ else None
        return k

    def deselect(self) -> None:
        """Highlight no spectrum; the fits shown stay the last selected one's."""
        self.selected = None

    @property
    def spec_type(self):
        """``SpectrumType`` of the spectrum whose fits are shown, or ``None``."""
        if self._spec_type is not None:
            return self._spec_type
        return getattr(self.latest_spectrum, "spec_type", None)

    def nearest(self, t) -> int:
        """
        Input-order index of the spectrum nearest in time (or number) to ``t``,
        of those the filter keeps.

        Parameters
        ----------
        t : float or numpy.datetime64
            On the axis of :meth:`times`.
        """
        times = self.times()
        if np.issubdtype(times.dtype, np.datetime64):
            d = np.abs((times - np.datetime64(t, "ns")).astype("int64").astype(float))
        else:
            d = np.abs(times - float(t))
        if self.kept is not None:
            d = np.where(self.kept, d, np.inf)
        return int(np.argmin(d))

    # ------------------------------------------------------------------
    # Feeding
    # ------------------------------------------------------------------

    def add(self, item) -> None:
        """
        Add one streamed result (a ``SpectrumFits``).

        Raises
        ------
        RuntimeError
            If the state was built without the run's windows and parameters
            (:meth:`from_table`).
        """
        if not self._windows:
            raise RuntimeError("This SeriesState has no windows or parameters; "
                               "build it with SeriesState.for_run to add results")
        fits = list(item.fits)
        table = ResultsTable.from_fits(fits, self._windows, self._params,
                                       self._geometries, self._dry_air)
        self.quantities.add(table.df)
        rows = table.targets()
        sid = fits[0].spectrum_id if fits else str(item.index)
        self._add_rows(rows, item.index, sid, {fr.window_label: fr for fr in fits})
        for fr in fits:
            self.latest_fits[fr.window_label] = fr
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

    @property
    def color_by(self) -> str | None:
        """
        Colour of the ratio points: a quantity's name (``plumeIR.quantities``),
        ``species`` (the y species' own colour), or ``None`` for one fixed
        colour.  Set in any spelling, kept in the canonical one.  The sun
        fraction of a series that is not solar is refused with a warning.

        Raises
        ------
        QuantityError
            On setting an unknown or ambiguous name.
        """
        return self._color_by

    @color_by.setter
    def color_by(self, choice: str | None) -> None:
        if choice is not None and str(choice).lower() in ("visible", "sun_fraction") \
                and not isinstance(self.geometry, SolarGeometry):
            logger.warning("color_by : %s needs a solar series: ignored", choice)
            choice = None
        self._color_by = None if choice is None else self.quantities.canonical(choice)

    @property
    def spectrum_ids(self) -> list[str]:
        """Ids of the received spectra, in input order."""
        return [self._ids[i] for i in self._sort()]

    def color_choices(self) -> list[str | None]:
        """
        Colours to step through: none, the usual ones with values
        (``QuantityTable.color_choices``), and the current one.
        """
        out = [None, *self.quantities.color_choices(self.spectrum_ids)]
        if self.color_by not in out:
            out.insert(1, self.color_by)
        return out

    def point_colors(self) -> PointColors | None:
        """
        Colours of the received spectra in input order, the same for every
        ratio; ``None`` when :attr:`color_by` is not a quantity, or no
        spectrum has a value.
        """
        if self.color_by in (None, "species") or not self.n_received:
            return None
        q = self.quantities.resolve(self.color_by, self.spectrum_ids)
        if self.kept is not None and q.name != "time":
            # Hidden spectra do not set the scale.
            q = replace(q, values=np.where(self.kept, q.values, np.nan))
        return point_colors(q)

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

    def newest_point(self, pair: tuple[str, str]) -> tuple[float, float]:
        """
        The ratio's ``(x, y)`` for the spectrum that arrived last, or for the
        selected one when inspecting (:meth:`select`).
        """
        if not self._order:
            return np.nan, np.nan
        i = self.selected
        if i is None:
            i = int(np.flatnonzero(self._sort() == len(self._order) - 1)[0])
        x, y, _, _ = self.ratio_points(pair)
        return float(x[i]), float(y[i])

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

    def ratio_fit(self, pair: tuple[str, str],
                  last: int | None = None) -> RatioFit | None:
        """
        The regression of one ratio, over the latest ``last`` spectra or all.

        Only the spectra the filter keeps.  Cached until the next spectrum
        arrives.
        """
        key = (tuple(pair), last, self.regression, self.filter_on)
        hit = self._fit_cache.get(key)
        if hit is not None and hit[0] == self.n_received:
            return hit[1]
        x, y, sx, sy = self.ratio_points(pair, last)
        if self.kept is not None:
            x = np.where(self.kept[-len(x):], x, np.nan)
        fit = fit_ratio(x, y, sx, sy, self.regression, self.ratio_correlation(pair, last))
        self._fit_cache[key] = (self.n_received, fit)
        return fit

    def final_ratios(self) -> dict[tuple[str, str], RatioFit | None]:
        """Every configured ratio regressed over all spectra received."""
        return {pair: self.ratio_fit(pair) for pair in self.ratios}
