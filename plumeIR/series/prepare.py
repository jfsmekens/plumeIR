"""
The end-to-end plumeIR pipeline, as a stream of results.

    config → build objects → load spectra → preprocess → build a Reference
           per window (RFM/mieEODG) → whole-spectrum products (background
           and wavenumber registration; report by default) → fit each
           spectrum (serial/parallel × NLLS/OE) → ResultsTable

Clients (the command line, a GUI) use it in three steps:

    setup = prepare_run("run.ini")            # everything before the first fit
    items = []
    for item in stream_run(setup, parallel=True):
        items.append(item)                    # one SpectrumFits per spectrum
        ...                                   # draw, update progress, maybe break
    table = collect_run(setup, items)         # what finished, as a table

A client stops a run by no longer reading the stream and closing it; the worker
pool is shut down (``plumeIR.retrieval.run.iter_retrieval``).
:func:`plumeIR.series.run.run` is the whole run, with the results folder
(``run_from_config`` was removed on 2026-12-10: ``run(config, save=False)``).

The reference build is the only RFM/mieEODG step and runs once per window
(cached and content-addressed); fitting is pure NumPy and parallelises across
spectra.  The heavy steps are imported as module-level names so they can be
substituted in tests.
"""

from __future__ import annotations

import logging
from collections.abc import Iterable, Iterator
from dataclasses import dataclass, replace
from pathlib import Path

from plumeIR.atmosphere import ProfileRecord, prepare_profile
from plumeIR.atmosphere.column import DryAirColumn, dry_air_column
from plumeIR.atmosphere.observer import observe
from plumeIR.preprocess.products import PreprocessReport, preprocess_products
from plumeIR.config.builder import build_from_config, build_from_raw, resolve_plume_temp
from plumeIR.config.parser import read_config
from plumeIR.config.paths import resolve_config_paths
from plumeIR.config.objects import LayerGeometry, PlotConfig, PreprocessConfig, SolarGeometry
from plumeIR.preprocess.sun import observe_sun
from plumeIR.preprocess.sun_fraction import SunFractions, measure_sun_fraction
from plumeIR.ephemeris import visible_range
from plumeIR.exceptions import ConfigError, PlumeIRError
from plumeIR.preprocess import preprocess_spectra
from plumeIR.reference import build_reference_for
from plumeIR.reference.reference import _resolve_cache_dir
from plumeIR.retrieval import ResultsTable
from plumeIR.retrieval.results import FitResult
from plumeIR.retrieval.run import SpectrumFits, spectrum_id, collect_results, iter_retrieval
from plumeIR.spectra import explain_no_spectra, load_spectra
from plumeIR.spectra.spectrum import resolve_instrument_ils

logger = logging.getLogger(__name__)


@dataclass(frozen=True)
class RunConfig:
    """
    A run's config, read and validated once.

    Attributes
    ----------
    raw : dict
        As :func:`~plumeIR.config.parser.read_config` gives it, paths
        resolved: what ``config.ini`` is written from.
    built : dict
        The config objects (:func:`~plumeIR.config.builder.build_from_raw`).
    path : Path or None
        The config file, or ``None`` for a config given as a dict.
    """
    raw:   dict
    built: dict
    path:  Path | None = None

    @property
    def name(self) -> str:
        """Stem of the results folder's name: the config file's stem."""
        return self.path.stem if self.path is not None else "series"


def build_config(config: str | Path | dict | RunConfig,
                 base_dir: str | Path | None = None) -> RunConfig:
    """
    Read and validate a run's config, for :func:`plumeIR.series.run.run`,
    :func:`~plumeIR.series.run.start_run` and :func:`prepare_run`.

    A config needs no file: a dict in :func:`~plumeIR.config.parser.read_config`'s
    layout is validated here, so its errors come before anything runs.

    Parameters
    ----------
    config : str, Path, dict or RunConfig
        A config file, or a dict in the layout of
        :func:`~plumeIR.config.parser.read_config` (sections ``'DATA'``,
        ``'GEOMETRY'``, ... and ``'fits'``), or a ``RunConfig`` (returned
        as it is).
    base_dir : str, Path or None
        For a dict: the directory relative paths are resolved against; the
        working directory if ``None``.

    Returns
    -------
    RunConfig
        The config as read (``raw``, written to ``config.ini``) and as built.

    Raises
    ------
    ConfigError
        If the file is missing, or the config does not validate.
    """
    if isinstance(config, RunConfig):
        return config
    if isinstance(config, dict):
        if "windows" in config and "fits" not in config:
            raise ConfigError("give the config as a file or as read_config's dict, not "
                              "already built objects: a results folder keeps the config "
                              "it ran")
        base = Path(base_dir) if base_dir is not None else Path.cwd()
        raw = resolve_config_paths(config, base)
        return RunConfig(raw=raw, built=build_from_raw(raw, base_dir=base))
    path = Path(config).expanduser().resolve()
    if not path.is_file():
        raise ConfigError(f"Config file not found: {path}")
    raw = resolve_config_paths(read_config(path), path.parent)
    return RunConfig(raw=raw, built=build_from_raw(raw, base_dir=path.parent), path=path)


@dataclass(frozen=True)
class RunSetup:
    """
    Everything a run needs before its first fit.

    Attributes
    ----------
    data, model, geometry, retrieval
        The typed config objects (see ``plumeIR.config.objects``).
        ``retrieval`` carries ``max_opd`` / ``apod_type`` as resolved from the
        data files.
    windows : dict
        ``FitWindowConfig`` per active window, keyed by label, in config order.
    params : dict
        ``ParameterSet`` per window label.
    references : dict
        ``Reference`` per window label.
    spectra : list of Spectrum
        Loaded and preprocessed spectra, in chronological order.
    plot : PlotConfig
        Ratio and display settings (``*PLOT``), read by the run state.
    preprocess : PreprocessConfig
        What was done to the spectra before the fits (``*PREPROCESS``).
    preprocess_report : PreprocessReport or None
        What the whole-spectrum preprocessing measured (and applied), per spectrum
        and for the run; ``None`` when the setup was built without it.
    profile : ProfileRecord or None
        How the profile was adjusted to the day (``*GEOMETRY sounding`` and
        the observer measurements); ``geometry.atm_path`` is then the
        profile built.  ``None``: the configured ``atm_path`` as it is.
    dry_air : DryAirColumn or None
        The air above the observer, for Xgas (solar); None in other geometries.
    """
    data:       object
    model:      object
    geometry:   object
    retrieval:  object
    windows:    dict
    params:     dict
    references: dict
    spectra:    list
    plot:       PlotConfig = PlotConfig()
    preprocess: PreprocessConfig = PreprocessConfig()
    preprocess_report: PreprocessReport | None = None
    profile:    ProfileRecord | None = None
    dry_air:    DryAirColumn | None = None

    @property
    def n_spectra(self) -> int:
        """Number of spectra the run will fit."""
        return len(self.spectra)


def warn_experimental(geometry, retrieval, windows=()) -> None:
    """
    Log a WARNING for each experimental option a run uses.  (v2 options v3
    never implemented, such as seed_param, were removed from the config on
    2026-11-12; the validator warns about them as unknown keys.)

    Supported: layer and emission geometries, and solar occultation for plume
    columns and ratios in mid-infrared windows with manual tracking, all with
    NLLS.  Solar in the near infrared or with an active tracker, optimal
    estimation, and in the layer geometry HF and aerosols (developer,
    2026-12-13: no v3 validation; a comparison with v2 could not validate
    them, v2's line shape being the documented cause of its HCl factor) run
    but are not validated on real data.

    Parameters
    ----------
    geometry
        The run's geometry object.
    retrieval
        The run's ``Retrieval``.
    windows : iterable of FitWindowConfig
        The run's windows, for options set per window.
    """
    if isinstance(geometry, SolarGeometry):
        nir = [w.label for w in windows
               if visible_range(0.5 * (w.wn_start + w.wn_stop)) == "nir"]
        if nir:
            logger.warning("Solar windows in the near infrared (%s) are experimental: "
                           "never run on validated real data", ", ".join(nir))
        if geometry.tracking == "active":
            logger.warning("Solar with tracking : active is experimental: only "
                           "hand-tracked spectra have been validated")
    if retrieval.retrieval_method == "oe":
        logger.warning(
            "Optimal estimation is experimental: it has not been validated on "
            "real data, and prior widths default to a quarter of each "
            "parameter's bounds unless sigma_prior is set (P11-7)")
    if isinstance(geometry, LayerGeometry):
        hf = [w.label for w in windows if "HF" in w.plume_gases]
        if hf:
            logger.warning(
                "HF in the layer geometry (%s) is experimental: no v3 validation; "
                "on the one dataset compared it reads 2.9x v2, plausibly v2's line "
                "shape as for HCl, unconfirmed", ", ".join(hf))
        aero = [f"{w.label} {list(w.plume_aero)}" for w in windows if w.plume_aero]
        if aero:
            logger.warning(
                "Aerosols in the layer geometry (%s) are experimental: aerosol "
                "retrieval is validated in the emission geometry only; on the one "
                "layer dataset tested a fitted WATER size sat on its lower bound "
                "in most spectra", "; ".join(aero))
    for window in windows:
        if not window.dual_gases:
            continue
        parts = ", ".join(f"{window.atm_name(g)} + {g}" for g in window.dual_gases)
        if isinstance(geometry, SolarGeometry):
            # An equilibrated plume is spectrally
            # almost ambient; both HCl parts free were degenerate on real data.
            logger.warning(
                "%s: %s as ambient and plume parts (%s) is experimental. The "
                "ambient part is held at the a priori profile unless "
                "fit_dual_atm frees it; fitting both was degenerate on the one "
                "dataset tested (error correlation -0.995 for HCl)",
                window.label, list(window.dual_gases), parts)
        else:
            logger.warning(
                "%s: %s fitted as ambient and plume parts (%s) is experimental: "
                "both parts are recovered from synthetic spectra, but on the "
                "only real dataset tested the ambient CO2 stays 1.5-1.6x the "
                "expected column", window.label, list(window.dual_gases), parts)


def prepare_spectra(cfg: dict, spectra: list | None = None
                    ) -> tuple[list, list, SunFractions | None]:
    """
    Load and preprocess the spectra of a config, before anything slow.

    Parameters
    ----------
    cfg : dict
        Built by :func:`~plumeIR.config.builder.build_from_config`.
    spectra : list of Spectrum or None
        Spectra already in memory, used instead of the config's data folder
        (``*DATA``); preprocessed the same way.

    Returns
    -------
    raw, spectra : list of Spectrum
        As loaded, and preprocessed; no spectrum dropped.
    fractions : SunFractions or None
        How much of the sun each spectrum saw (solar only).

    Raises
    ------
    PlumeIRError
        If no spectra are found.
    """
    data, geometry, pre = cfg["data"], cfg["geometry"], cfg["preprocess"]
    if spectra is not None:
        raw = list(spectra)
        if not raw:
            raise PlumeIRError("No spectra given")
    else:
        raw = load_spectra(data)
        if not raw:
            raise PlumeIRError(explain_no_spectra(data))
    spectra = preprocess_spectra(raw, geometry, data, pre)
    fractions = None
    if isinstance(geometry, SolarGeometry):
        fractions = measure_sun_fraction(
            spectra, cfg["windows"], min_sun_fraction=pre.min_sun_fraction,
            full_sun=pre.full_sun, full_sun_window=pre.full_sun_window,
            full_sun_warmup=pre.full_sun_warmup)
    return raw, spectra, fractions


def prepare_run(
    config: str | Path | dict,
    *,
    recompute: bool = False,
    cache_dir: str | Path | None = None,
    spectra: list | None = None,
) -> RunSetup:
    """
    Load spectra and build references: every step before fitting.

    The spectra come first, so a data folder or file filter that matches
    nothing fails at once, with :func:`~plumeIR.spectra.explain_no_spectra`
    naming the key to change, rather than after the reference build.

    Parameters
    ----------
    config : str, Path, dict or RunConfig
        A config file, a dict in :func:`~plumeIR.config.parser.read_config`'s
        layout (sections and ``'fits'``), :func:`build_config`'s result, or
        the config objects already built
        by :func:`~plumeIR.config.builder.build_from_config` or
        :func:`~plumeIR.config.builder.build_from_raw`.
    recompute : bool
        Ignore cached references and rebuild them.
    cache_dir : str, Path or None
        Reference cache directory (overrides the model/default location).
    spectra : list of Spectrum or None
        Spectra already in memory, instead of the config's data folder;
        preprocessed as loaded ones are.

    Returns
    -------
    RunSetup

    Raises
    ------
    PlumeIRError
        If no spectra are found (or a subclass, from the config or reference
        steps).
    """
    if isinstance(config, RunConfig):
        cfg = config.built
    elif isinstance(config, (str, Path)):
        cfg = build_from_config(config)
    elif "fits" in config and "windows" not in config:      # read_config's layout
        cfg = build_config(config).built
    else:
        cfg = config
    data, model, geometry, retrieval = (
        cfg["data"], cfg["model"], cfg["geometry"], cfg["retrieval"]
    )
    warn_experimental(geometry, retrieval, cfg["windows"])

    # Spectra first: a wrong data_dir or file filter fails in seconds, not
    # after minutes of reference building.
    raw, spectra, fractions = prepare_spectra(cfg, spectra)
    if isinstance(geometry, SolarGeometry):
        # Where the sun was (elevation, uncertainty); spectra below min_elev
        # or min_sun_fraction dropped.
        sun_table = fractions.table([spectrum_id(s) for s in spectra])
        spectra = observe_sun(spectra, geometry, fractions)
        sun_table["fitted"] = sun_table["spectrum_id"].isin(
            {spectrum_id(s) for s in spectra})
        kept = {s.filename for s in spectra}
        raw = [r for r in raw if r.filename in kept]
    # The air at the observer per spectrum (*GEOMETRY obs_*, obs_log): from
    # the log at each spectrum's time, else the single values.
    spectra = observe(spectra, geometry)
    # The profile adjusted to the day (*GEOMETRY sounding, then the observer
    # measurements), before anything reads atm_path; emission's plume
    # temperature then comes from it.
    geometry, profile = prepare_profile(
        geometry, spectra, _resolve_cache_dir(cache_dir, model))
    if profile is not None:
        geometry = resolve_plume_temp(geometry, profile_built=True)
    # max_opd / apod_type from the data files, once for the run, so the setup
    # carries the values the fits will use.  The references are built from the
    # config's retrieval settings, as before, so their cache keys are unchanged.
    resolved = resolve_instrument_ils(retrieval, spectra)
    # The dry-air column for Xgas, from the profile the fits use.  Gravity
    # needs the latitude (0.5% between equator and pole), which a solar
    # config with a fixed elev may leave out: no Xgas then.
    dry_air = None
    if isinstance(geometry, SolarGeometry):
        if geometry.lat is None:
            logger.warning("No Xgas: the dry-air column needs *GEOMETRY lat "
                           "(gravity), which is not set")
        else:
            dry_air = dry_air_column(geometry.atm_path, geometry.obs_height,
                                     geometry.lat, geometry.obs_pres)
            logged = {spectrum_id(s): s.observer.pres for s in spectra
                      if s.observer is not None and "pres" in s.observer.logged}
            if logged:
                dry_air = dry_air.with_pressures(logged)

    references: dict = {}
    params:     dict = {}
    windows:    dict = {}
    for window, pset in zip(cfg["windows"], cfg["params"]):
        logger.info("Building reference for window '%s'", window.label)
        references[window.label] = build_reference_for(
            geometry, window, retrieval, model, pset,
            cache_dir=cache_dir, recompute=recompute,
        )
        params[window.label] = pset
        windows[window.label] = window

    # Whole-spectrum preprocessing products: measurements
    # before the fits.  In report mode the spectra come back unchanged.
    products_input = _PreprocessInput(
        data=data, model=model, geometry=geometry, retrieval=resolved,
        windows=windows, params=params, references=references,
        preprocess=cfg["preprocess"], raw=list(raw), spectra=list(spectra))
    spectra, preprocess_report = preprocess_products(products_input, cache_dir=cache_dir)
    if isinstance(geometry, SolarGeometry):
        preprocess_report = replace(preprocess_report, table=sun_table,
                                    sun=tuple(fractions.summary_lines()))

    return RunSetup(data=data, model=model, geometry=geometry,
                    retrieval=resolved, windows=windows, params=params,
                    references=references, spectra=list(spectra),
                    plot=cfg.get("plot", PlotConfig()),
                    preprocess=cfg["preprocess"],
                    preprocess_report=preprocess_report,
                    profile=profile, dry_air=dry_air)


@dataclass(frozen=True)
class _PreprocessInput:
    """What the whole-spectrum preprocessing reads: the setup plus the raw spectra."""
    data:        object
    model:       object
    geometry:    object
    retrieval:   object
    windows:     dict
    params:      dict
    references:  dict
    preprocess:  PreprocessConfig
    raw:         list
    spectra:     list


def stream_run(
    setup: RunSetup,
    *,
    parallel:  bool = False,
    n_workers: int | None = None,
    sigma=None,
) -> Iterator[SpectrumFits]:
    """
    Fit a prepared run, yielding each spectrum's results as they finish.

    Parameters
    ----------
    setup : RunSetup
        From :func:`prepare_run`.
    parallel : bool
        Run fits in a spawn process pool across spectra.  Items then arrive in
        completion order; ``SpectrumFits.index`` gives the input order.
    n_workers : int or None
        Worker count for the pool.
    sigma : np.ndarray, float or None
        Measurement 1σ passed to each fit (used by OE; weights NLLS).

    Returns
    -------
    Iterator[SpectrumFits]
        Close it (or stop iterating and drop it) to stop the run.

    Raises
    ------
    FitError
        If the config sets ``update_params`` (warm start from the previous
        spectrum, which is sequential) and ``parallel`` is True.
    """
    return iter_retrieval(
        setup.spectra, setup.references, setup.params, setup.windows,
        setup.geometry, setup.retrieval,
        parallel=parallel, n_workers=n_workers, sigma=sigma,
        update_params=setup.retrieval.update_params,
    )


def collect_run(setup: RunSetup, items: Iterable[SpectrumFits]) -> ResultsTable:
    """
    Turn a run's stream, or the items read from it so far, into one table.

    Parameters
    ----------
    setup : RunSetup
        The run the items belong to.
    items : iterable of SpectrumFits
        A stream from :func:`stream_run` (consumed), or a list of items kept
        while reading one — a stopped run gives a table of what finished.

    Returns
    -------
    ResultsTable
        Rows in input order.
    """
    return collect_results(items, setup.windows, setup.params, setup.geometry,
                           dry_air=setup.dry_air)


def fit_spectrum(spectrum, setup: RunSetup, *, sigma=None) -> dict[str, FitResult]:
    """
    Fit one spectrum with a prepared run's references and parameters.

    The run's own per-spectrum step (``retrieval.run.fit_windows``), so a
    spectrum fitted here gives what the run gives it.

    Parameters
    ----------
    spectrum : Spectrum
        Fitted as given.  The spectra of the run, preprocessed, are
        ``setup.spectra``; a spectrum from elsewhere (a file, an array, a
        synthetic model) gets no preprocessing (self subtraction, wavenumber
        registration in ``apply`` mode).
    setup : RunSetup
        From :func:`prepare_run`.
    sigma : np.ndarray, float or None
        Measurement 1σ (required by OE; weights NLLS).

    Returns
    -------
    dict[str, FitResult]
        By window label, in window order.

    Raises
    ------
    FitError
        For an unknown retrieval method, or OE without ``sigma``.
    """
    item = next(iter_retrieval(
        [spectrum], setup.references, setup.params, setup.windows,
        setup.geometry, setup.retrieval, sigma=sigma))
    return {fr.window_label: fr for fr in item.fits}
