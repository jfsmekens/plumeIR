"""
iter_retrieval / run_retrieval — fits over spectra × windows (serial or parallel).

Backend-agnostic (NLLS or OE, chosen from ``Retrieval.retrieval_method``) and
concurrency is selectable: ``parallel=False`` runs in-process; ``parallel=True``
uses a spawn ``ProcessPoolExecutor`` that parallelises **across spectra** — each
worker fits all windows for one spectrum.

This parallelises cleanly because forward evaluation is pure NumPy at fit time
(RFM / mieEODG run only when the ``Reference`` is built, beforehand) and the
``Reference`` / ``ParameterSet`` / ``FitResult`` are immutable — no shared
mutable state.  Workers receive the references via a one-time initializer
(spawn has no shared memory, so each worker holds its own copy; for large LUTs
this bounds the worker count — a future optimisation is to load them from the
content-addressed cache per worker instead of pickling through initargs).

A run is a **stream**: :func:`iter_retrieval` is a generator yielding one
:class:`SpectrumFits` per spectrum as soon as its fits finish (in completion
order when parallel).  A client that stops reading — a STOP button, a ``break``
— closes the generator, which shuts the worker pool down.  :func:`run_retrieval`
is the stream collected into one ``ResultsTable`` (:func:`collect_results`).
"""

from __future__ import annotations

import dataclasses

import logging
import multiprocessing as mp
import os
import pickle
import tempfile
from collections.abc import Iterable, Iterator, Sequence
from concurrent.futures import ProcessPoolExecutor, as_completed
from concurrent.futures.process import BrokenProcessPool
from dataclasses import dataclass
from pathlib import Path

import numpy as np

from plumeIR.exceptions import FitError
from plumeIR.forward.factory import build_forward_model
from plumeIR.config.objects import (
    EmissionGeometry, FitWindowConfig, LayerGeometry, SolarGeometry,
)
from plumeIR.parameters.parameter import ParameterKind, ParameterSet
from plumeIR.retrieval.nlls import NonLinearLeastSquares
from plumeIR.retrieval.oe import OptimalEstimation
from plumeIR.retrieval.results import FitResult
from plumeIR.retrieval.results import ResultsTable

logger = logging.getLogger(__name__)


def seed_polynomial(params: ParameterSet, measured: np.ndarray) -> ParameterSet:
    """
    Seed the constant background term ``poly0`` from the measured spectrum's
    level, returning a new ParameterSet.  The run does this for every
    spectrum and window (:func:`fit_windows`); a script fitting a window
    itself does the same.

    The background polynomial is unbounded and carries the continuum in the
    spectrum's native units, so it must start at the right magnitude — ~counts
    for a single beam, ~radiance for emission, ~1 for transmittance.  Seeding
    from the data is mode-agnostic (no normalisation, which would be invalid for
    radiance/transmittance).
    """
    poly = params.names_by_kind(ParameterKind.POLYNOMIAL)
    if not poly:
        return params
    return params.seeded({poly[0]: float(np.nanmedian(measured))})


def build_backend(method: str, max_nfev: int | None = 4000):
    """
    Instantiate a retrieval backend from ``retrieval_method``.

    ``max_nfev`` caps NLLS function evaluations — high enough that a strong
    plume's gas scaling can climb several orders of magnitude from the prior,
    low enough that a genuinely non-converging fit gives up rather than hangs.
    """
    m = method.lower()
    if m == "nlls":
        return NonLinearLeastSquares(max_nfev=max_nfev)
    if m == "oe":
        return OptimalEstimation()
    raise FitError(f"unknown retrieval_method {method!r} (expected 'nlls' or 'oe')")


def spectrum_id(spectrum) -> str:
    """
    Stable identifier for a spectrum: its timestamp (ISO), else its file
    name's stem.  The ``spectrum_id`` column of every results table.
    """
    ts = getattr(spectrum, "timestamp", None)
    if ts is not None:
        return ts.isoformat()
    fn = getattr(spectrum, "filename", None)
    return fn.stem if fn is not None else str(id(spectrum))


def _solar_kwargs(spectrum, geometry, sid: str) -> dict:
    """
    Per-spectrum forward-model input of the solar geometry: the true solar
    elevation from the spectrum's sun observation
    (:func:`plumeIR.preprocess.sun.observe_sun`), at which the slant tables
    are queried.

    Raises
    ------
    FitError
        For a solar spectrum without a sun observation.
    """
    if not isinstance(geometry, SolarGeometry):
        return {}
    if spectrum.sun is None:
        raise FitError(f"Spectrum {sid}: no solar elevation (the sun observation "
                       f"is set by prepare_run for solar runs)")
    return {"elevation": spectrum.sun.elevation, "sigma_elev": spectrum.sun.sigma_elev}


def _hold(params: ParameterSet, name: str) -> ParameterSet:
    """A copy of ``params`` with ``name`` held at its current value."""
    return ParameterSet([dataclasses.replace(p, vary=False) if p.name == name else p
                         for p in params])


def fit_windows(spectrum, *, references, params, windows, geometry,
                retrieval, backend, sigma=None, seeds=None) -> list[FitResult]:
    """
    Fit every window of one spectrum, in window order: the run's
    per-spectrum step.

    Windows are fitted in order because a window may take a temperature or a
    shift from an earlier one (``plume_temp_from``, ``atm_temp_from``,
    ``shift_from``).  :func:`plumeIR.series.prepare.fit_spectrum` calls it
    with a prepared run's objects.

    Parameters
    ----------
    spectrum : Spectrum
        Fitted as given (no preprocessing is applied here).
    references, params, windows : dict
        By window label: ``Reference``, ``ParameterSet``, ``FitWindowConfig``.
    geometry, retrieval
        The run's geometry and ``Retrieval``.
    backend
        From :func:`build_backend`.
    sigma : np.ndarray, float or None
        Measurement 1σ (used by OE; weights NLLS).
    seeds : dict or None
        Window label → values dict, for ``update_params`` warm-starting:
        pre-loads the varied parameters from a previous spectrum's fit;
        ``poly0`` is always re-seeded from *this* spectrum's continuum.

    Returns
    -------
    list of FitResult
        One per window.
    """
    sid = spectrum_id(spectrum)
    out: list[FitResult] = []
    done: dict[str, FitResult] = {}
    for label, window in windows.items():
        base = params[label]
        if seeds and label in seeds:
            warm = {n: seeds[label][n] for n in base.varied_names()
                    if n in seeds[label]}
            base = base.seeded(warm)
        base = _logged_observer(base, spectrum, geometry, sid)
        base = _staged_temps(base, window, done, sid)
        base = _staged_shift(base, window, done, sid)
        base = _measured_dt_prox(base, spectrum, geometry, references[label], sid)
        trimmed = spectrum.trim(window.wn_start, window.wn_stop)
        pset = seed_polynomial(base, trimmed.y)            # per-spectrum poly0
        extra = _solar_kwargs(spectrum, geometry, sid)
        nfev_first = 0
        if getattr(retrieval, "stage_fov", False) and "fov" in pset.varied_names():
            # Stage 1: fov held at its start, so the columns move first; stage
            # 2 starts from there with fov free.  A failed first stage falls
            # back to the plain fit from the original start.
            held = _hold(pset, "fov")
            first = backend.fit(
                build_forward_model(references[label], held, geometry, retrieval,
                                    window, trimmed.wn, **extra),
                held, trimmed.y, sigma=sigma, window_label=label, spectrum_id=sid)
            if first.success:
                pset = pset.seeded({n: first.values[n] for n in held.varied_names()})
                nfev_first = first.nfev
        forward = build_forward_model(
            references[label], pset, geometry, retrieval, window, trimmed.wn,
            **extra,
        )
        fr = backend.fit(
            forward, pset, trimmed.y,
            sigma=sigma, window_label=label, spectrum_id=sid,
        )
        if nfev_first:
            fr = dataclasses.replace(fr, nfev=fr.nfev + nfev_first)
        # The gas-free continuum at the fitted values, for display (v2's bkg).
        p_fit = np.array([fr.values[n] for n in fr.varied_names], dtype=float)
        continuum = forward.continuum(p_fit)
        if continuum is not None:
            fr = dataclasses.replace(fr, continuum=continuum)
        # Per-spectrum column conversions (solar: scd, vcd, airmass).
        column_refs = forward.column_references()
        if column_refs:
            fr = dataclasses.replace(fr, column_refs=column_refs)
        out.append(fr)
        done[label] = fr
    return out


def _staged_temps(base: ParameterSet, window: FitWindowConfig,
                  done: dict[str, FitResult], sid: str) -> ParameterSet:
    """
    Hold staged temperatures at the source windows' fits for this spectrum.

    ``window.plume_temp_from`` (``plume_temp``) and ``window.atm_temp_from``
    (``atm_temp``) each name an earlier window (the validator checks the
    order), whose result for the same spectrum is in ``done``.  A failed or
    missing source fit leaves the a priori in place, logged at DEBUG; the
    receiving window's results then record which temperature was used.

    Parameters
    ----------
    base : ParameterSet
        The receiving window's parameters (staged temperatures fixed).
    window : FitWindowConfig
        The receiving window.
    done : dict[str, FitResult]
        This spectrum's fits so far, by window label.
    sid : str
        Spectrum identifier, for the log.

    Returns
    -------
    ParameterSet
        ``base`` itself when nothing is staged, else a seeded copy.
    """
    staged = {}
    for name, src in (("plume_temp", window.plume_temp_from),
                      ("atm_temp", window.atm_temp_from)):
        if src is None:
            continue
        source = done.get(src)
        if source is None or not source.success or name not in source.values:
            logger.debug("%s %s: no %s from %s; holding the a priori %.1f K",
                         sid, window.label, name, src, base[name].value)
            continue
        lo, hi = base[name].bounds
        staged[name] = min(max(float(source.values[name]), lo), hi)
    return base.seeded(staged) if staged else base


def _logged_observer(base: ParameterSet, spectrum, geometry, sid: str) -> ParameterSet:
    """
    Seed parameters from this spectrum's logged observer readings (``obs_log``).

    The series is built from the log's median; per spectrum, the reading at
    its time (:class:`plumeIR.atmosphere.observer.ObserverReading`, logged
    quantities only):

    - layer: ``atm_temp`` at the logged temperature, held or as the start
      as its ``vary`` says (``atm_temp_from`` still wins, applied after);
    - emission: ``dt_prox`` the logged temperature minus the median (an
      analytic offset of the proximal layer), held or as the start, and the
      ``H2O_sc`` start scaled by the logged H2O over the median's
      (:func:`~plumeIR.atmosphere.observer.vmr_ratio`).

    Each value is clipped to the parameter's bounds, with a warning.  Solar
    uses the logged pressure after the fits (the Xgas dry-air column).

    Parameters
    ----------
    base : ParameterSet
        The window's parameters.
    spectrum : Spectrum
        With ``observer`` (None, or nothing logged: ``base`` returned).
    geometry
        The series' geometry (the medians).
    sid : str
        Spectrum identifier, for messages.

    Returns
    -------
    ParameterSet
    """
    reading = getattr(spectrum, "observer", None)
    if reading is None or not reading.logged:
        return base
    names = base.names()
    seeds: dict[str, float] = {}
    if isinstance(geometry, LayerGeometry) and "temp" in reading.logged \
            and "atm_temp" in names:
        seeds["atm_temp"] = reading.temp
    elif isinstance(geometry, EmissionGeometry):
        from plumeIR.atmosphere.observer import built_values, vmr_ratio
        if "temp" in reading.logged and "dt_prox" in names and geometry.obs_temp is not None:
            seeds["dt_prox"] = reading.temp - geometry.obs_temp
        ratio = vmr_ratio(reading, built_values(geometry))
        if ratio is not None and "H2O_sc" in names:
            seeds["H2O_sc"] = base["H2O_sc"].value * ratio
    clipped = {}
    for name, value in seeds.items():
        lo, hi = base[name].bounds
        if not lo <= value <= hi:
            logger.warning("%s: %s %.4g from obs_log clipped to [%g, %g]",
                           sid, name, value, lo, hi)
        clipped[name] = min(max(float(value), lo), hi)
    return base.seeded(clipped) if clipped else base


def _measured_dt_prox(base: ParameterSet, spectrum, geometry, reference,
                      sid: str) -> ParameterSet:
    """
    Hold ``dt_prox`` at this spectrum's measured near-field air temperature.

    With ``GEOMETRY.dt_prox_from : opaque_bt`` (emission), ``dt_prox`` is the
    spectrum's opaque-band brightness temperature
    (:func:`plumeIR.preprocess.envelope.opaque_brightness_temperature`, the
    air within metres of the instrument) minus the profile's temperature at
    ``obs_height`` (``Reference.T_surface``), clipped to its bounds.  The
    offset is applied to the whole proximal layer, i.e. the profile's error
    at the observer is taken as uniform up to the plume.  Without a brightness temperature (no positive radiance)
    the configured ``dt_prox`` stays, logged at WARNING.

    Parameters
    ----------
    base : ParameterSet
        The window's parameters (``dt_prox`` held by the builder).
    spectrum : Spectrum
        The whole calibrated spectrum, before trimming to the window.
    geometry : EmissionGeometry or other
        Anything else passes ``base`` through.
    reference : Reference
        The window's reference, for ``T_surface``.
    sid : str
        Spectrum identifier, for messages.

    Returns
    -------
    ParameterSet

    Raises
    ------
    FitError
        When the spectrum reaches no opaque band, or the reference has no
        surface temperature.
    """
    if not isinstance(geometry, EmissionGeometry) or geometry.dt_prox_from is None \
            or "dt_prox" not in base.names():
        return base
    from plumeIR.preprocess.envelope import (OPAQUE_BT_BANDS, covers_opaque_band,
                                             opaque_brightness_temperature)
    if not covers_opaque_band(spectrum.wn):
        bands = ", ".join(f"{a:.0f}-{b:.0f}" for a, b in OPAQUE_BT_BANDS)
        raise FitError(
            f"Spectrum {sid}: dt_prox_from : opaque_bt needs an opaque band "
            f"({bands} cm-1) in the spectrum, which spans "
            f"{float(np.nanmin(spectrum.wn)):.0f}-{float(np.nanmax(spectrum.wn)):.0f} cm-1")
    t_obs = getattr(reference, "T_surface", None)
    if t_obs is None:
        raise FitError(f"Spectrum {sid}: the reference has no temperature at "
                       f"obs_height (T_surface), needed by dt_prox_from")
    bt = opaque_brightness_temperature(spectrum.wn, spectrum.y)
    if not np.isfinite(bt):
        logger.warning("%s: no opaque-band brightness temperature; dt_prox held "
                       "at the configured %.2f K", sid, base["dt_prox"].value)
        return base
    lo, hi = base["dt_prox"].bounds
    dt = bt - float(t_obs)
    if not lo <= dt <= hi:
        logger.warning("%s: measured dt_prox %+.2f K (brightness temperature "
                       "%.2f K, profile %.2f K) clipped to [%g, %g]",
                       sid, dt, bt, t_obs, lo, hi)
    return base.seeded({"dt_prox": min(max(dt, lo), hi)})


def _staged_shift(base: ParameterSet, window: FitWindowConfig,
                  done: dict[str, FitResult], sid: str) -> ParameterSet:
    """
    Start ``shift`` at the source window's fit for this spectrum.

    ``window.shift_from`` names an earlier window (the validator checks the
    order).  Unlike the staged temperatures the value is a starting point:
    ``shift`` keeps its own ``vary``.  A failed or missing source fit leaves
    the a priori, logged at DEBUG.

    Parameters
    ----------
    base : ParameterSet
        The receiving window's parameters.
    window : FitWindowConfig
        The receiving window.
    done : dict[str, FitResult]
        This spectrum's fits so far, by window label.
    sid : str
        Spectrum identifier, for the log.

    Returns
    -------
    ParameterSet
        ``base`` itself when nothing is passed, else a seeded copy.
    """
    src = window.shift_from
    if src is None or "shift" not in base.names():
        return base
    source = done.get(src)
    if source is None or not source.success or "shift" not in source.values:
        logger.debug("%s %s: no shift from %s; starting at the a priori %.4f",
                     sid, window.label, src, base["shift"].value)
        return base
    lo, hi = base["shift"].bounds
    return base.seeded({"shift": min(max(float(source.values["shift"]), lo), hi)})


# ---------------------------------------------------------------------------
# Parallel worker state — set once per worker process by the initializer.
# ---------------------------------------------------------------------------
_WORKER: dict = {}


def _init_worker(state_file: str) -> None:
    """Load the run's objects in a worker, from the file the parent wrote."""
    with open(state_file, "rb") as fh:
        (references, params, windows, geometry, retrieval, method,
         sigma, max_nfev) = pickle.load(fh)
    _WORKER.clear()
    _WORKER.update(
        references=references, params=params, windows=windows,
        geometry=geometry, retrieval=retrieval,
        backend=build_backend(method, max_nfev), sigma=sigma,
    )


def _worker_fit(spectrum) -> list[FitResult]:
    return fit_windows(spectrum, **_WORKER)


@dataclass(frozen=True)
class SpectrumFits:
    """
    One item of a run's stream: every window's fit for one spectrum.

    Attributes
    ----------
    index : int
        Position of the spectrum in the run's (chronological) input order.
        Parallel runs yield in completion order, so use this to re-order.
    n_spectra : int
        Number of spectra in the run, for progress display.
    spectrum : Spectrum
        The measured spectrum that was fitted (full range, not trimmed).
    fits : tuple of FitResult
        One result per window, in window order.
    """
    index:     int
    n_spectra: int
    spectrum:  object
    fits:      tuple[FitResult, ...]


def _iter_parallel(spectra: Sequence, n_workers: int | None,
                   initargs: tuple) -> Iterator[tuple[int, list[FitResult]]]:
    """
    Fit spectra in a spawn process pool, yielding ``(index, fits)`` as each
    spectrum finishes.

    The pool is created on the first ``next()`` and shut down in ``finally``,
    so it is released however the consumer leaves: exhausted, ``close()``-d,
    garbage-collected or by an exception.  On an early stop, queued spectra are
    cancelled and only those already handed to a worker run to completion.

    The run's objects (references above all, often tens of MB) reach the
    workers through a temporary file, not as the pool's ``initargs``: those
    are written into a pipe the parent itself holds open, so a worker that
    dies while starting (a script without the ``__main__`` guard) left the
    parent blocked on a full pipe for ever.  With a file the parent gets
    ``BrokenProcessPool`` and raises a ``FitError`` that says so.
    """
    fd, state_file = tempfile.mkstemp(prefix="plumeIR_workers_", suffix=".pkl")
    try:
        with os.fdopen(fd, "wb") as fh:
            pickle.dump(initargs, fh, protocol=pickle.HIGHEST_PROTOCOL)
        pool = ProcessPoolExecutor(
            max_workers=n_workers, mp_context=mp.get_context("spawn"),
            initializer=_init_worker, initargs=(state_file,),
        )
        try:
            futures = {pool.submit(_worker_fit, s): i for i, s in enumerate(spectra)}
            for fut in as_completed(futures):
                try:
                    fits = fut.result()
                except BrokenProcessPool as exc:
                    raise FitError(
                        "A worker process of the parallel run stopped (see the error "
                        "printed above). If it stopped while starting: from a script, "
                        "the run must be started under 'if __name__ == \"__main__\":', "
                        "since macOS and Windows start workers by re-importing the "
                        "script") from exc
                yield futures[fut], fits
        finally:
            pool.shutdown(wait=True, cancel_futures=True)
    finally:
        Path(state_file).unlink(missing_ok=True)


def iter_retrieval(
    spectra:    Sequence,
    references: dict,
    params:     dict,
    windows:    dict,
    geometry,
    retrieval,
    *,
    parallel:      bool = False,
    n_workers:     int | None = None,
    sigma=None,
    update_params: bool = False,
    max_nfev:      int = 4000,
) -> Iterator[SpectrumFits]:
    """
    Fit all spectra and windows, streaming each spectrum's results as they finish.

    Arguments are checked at once; no fit runs until the first ``next()``.
    Serial runs yield in input order;
    parallel runs in completion order (see ``SpectrumFits.index``).  To stop a
    run, stop reading and close the generator (``gen.close()``, or leave a
    ``for`` loop over it and drop it): the worker pool is shut down, queued
    spectra are cancelled, and fits already running in a worker finish first.

    Parameters
    ----------
    spectra : sequence of Spectrum
        Measured spectra to fit (chronological order matters for
        ``update_params``).
    references, params, windows : dict
        Keyed by window label: the ``Reference``, ``ParameterSet`` and
        ``FitWindowConfig`` for each window.
    geometry, retrieval
        The run geometry and retrieval config (the latter selects the backend
        via ``retrieval_method``).
    parallel : bool
        Run fits in a spawn process pool across spectra.
    n_workers : int or None
        Worker count for the pool (``None`` → executor default).
    sigma : np.ndarray, float or None
        Measurement 1σ passed to each fit (used by OE; weights NLLS).
    update_params : bool
        Warm-start each spectrum's fit from the previous spectrum's successful
        result (per window).  Sequential, so it requires ``parallel=False``.
    max_nfev : int
        NLLS function-evaluation cap (see :func:`build_backend`).

    Returns
    -------
    Iterator[SpectrumFits]
        A generator yielding one item per spectrum.

    Raises
    ------
    FitError
        If ``update_params`` is combined with ``parallel``, or the retrieval
        method is unknown.
    """
    # Checked here, eagerly, rather than inside the generator, where it would
    # only surface on the first next().
    if parallel and update_params:
        raise FitError("update_params requires serial execution (parallel=False)")
    if retrieval.retrieval_method.lower() not in ("nlls", "oe"):
        raise FitError(f"unknown retrieval_method {retrieval.retrieval_method!r} "
                       "(expected 'nlls' or 'oe')")
    if retrieval.retrieval_method.lower() == "oe" and sigma is None:
        logger.warning(
            "OE without a measurement noise: every point is given sigma = 1.0 "
            "in the spectrum's units, so the posterior errors are not "
            "calibrated. Pass sigma to read them as uncertainties")
    if getattr(geometry, "obs_log", None) is not None:
        logger.info("Observer log %s: %s per spectrum from the logged readings",
                    Path(geometry.obs_log).name,
                    {LayerGeometry: "atm_temp", EmissionGeometry: "dt_prox and the H2O_sc start",
                     SolarGeometry: "the Xgas dry-air column"}.get(type(geometry), "nothing"))
    if isinstance(geometry, EmissionGeometry) and geometry.dt_prox_from is not None:
        t_obs = sorted({round(float(r.T_surface), 2) for r in references.values()
                        if getattr(r, "T_surface", None) is not None})
        logger.info("dt_prox per spectrum: opaque-band brightness temperature minus "
                    "the profile at obs_height (%s K)", ", ".join(f"{t:.2f}" for t in t_obs))
    return _stream(spectra, references, params, windows, geometry, retrieval,
                   parallel=parallel, n_workers=n_workers, sigma=sigma,
                   update_params=update_params, max_nfev=max_nfev)


def _stream(spectra, references, params, windows, geometry, retrieval, *,
            parallel, n_workers, sigma, update_params,
            max_nfev) -> Iterator[SpectrumFits]:
    """The generator behind :func:`iter_retrieval` (arguments as there)."""
    # Resolve the ILS from the data files before anything is fitted.  A wrong
    # max_opd is silently absorbed by a fitted fov and biases retrieved
    # columns by tens of percent, so this must not be left to the config.
    from plumeIR.spectra.spectrum import resolve_instrument_ils
    retrieval = resolve_instrument_ils(retrieval, spectra)

    method = retrieval.retrieval_method
    n = len(spectra)
    done = 0
    mode = "parallel" if parallel else "serial"
    try:
        if parallel:
            source = _iter_parallel(
                spectra, n_workers,
                (references, params, windows, geometry, retrieval,
                 method, sigma, max_nfev),
            )
            try:
                for i, fits in source:
                    done += 1
                    yield SpectrumFits(i, n, spectra[i], tuple(fits))
            finally:
                source.close()          # shuts the pool down now, not at GC
        else:
            backend = build_backend(method, max_nfev)
            seeds: dict = {}                   # window label → last good fit values
            for i, spectrum in enumerate(spectra):
                fits = fit_windows(
                    spectrum, references=references, params=params,
                    windows=windows, geometry=geometry, retrieval=retrieval,
                    backend=backend, sigma=sigma,
                    seeds=seeds if update_params else None,
                )
                if update_params:
                    for fr in fits:
                        if fr.success:
                            seeds[fr.window_label] = fr.values
                done += 1
                yield SpectrumFits(i, n, spectrum, tuple(fits))
    except GeneratorExit:
        logger.info("Retrieval stopped after %d of %d spectra (%s)", done, n, mode)
        raise

    logger.info(
        "Retrieval complete: %d spectra × %d windows = %d fits (%s, %s%s)",
        n, len(windows), n * len(windows), method, mode,
        ", warm-start" if update_params else "",
    )


def collect_results(
    stream:   Iterable[SpectrumFits],
    windows:  dict,
    params:   dict,
    geometry,
    dry_air=None,
) -> ResultsTable:
    """
    Collect a run's stream, or the part of it already read, into one table.

    Parameters
    ----------
    stream : iterable of SpectrumFits
        A generator from :func:`iter_retrieval` (consumed here), or the items a
        client kept while reading it.  Rows are put in input order
        (``SpectrumFits.index``), whatever order they arrived in.
    windows, params : dict
        ``FitWindowConfig`` and ``ParameterSet`` keyed by window label.
    geometry
        The run geometry, which supplies the P/T for unit conversions.
    dry_air : DryAirColumn or None
        The air above the observer, for the Xgas columns (solar); see
        :meth:`ResultsTable.from_fits`.

    Returns
    -------
    ResultsTable
    """
    items = sorted(stream, key=lambda item: item.index)
    fits = [fr for item in items for fr in item.fits]
    geometries = {label: geometry for label in windows}
    return ResultsTable.from_fits(fits, windows, params, geometries=geometries,
                                  dry_air=dry_air)


def run_retrieval(
    spectra,
    references: dict,
    params:     dict,
    windows:    dict,
    geometry,
    retrieval,
    *,
    parallel:      bool = False,
    n_workers:     int | None = None,
    sigma=None,
    update_params: bool = False,
    max_nfev:      int = 4000,
) -> ResultsTable:
    """
    Run the retrieval over all spectra and windows and collect the results.

    :func:`iter_retrieval` read to the end and passed to
    :func:`collect_results`.

    Parameters
    ----------
    spectra : sequence of Spectrum
        Measured spectra to fit (chronological order matters for
        ``update_params``).
    references, params, windows : dict
        Keyed by window label: the ``Reference``, ``ParameterSet`` and
        ``FitWindowConfig`` for each window.
    geometry, retrieval
        The run geometry and retrieval config (the latter selects the backend
        via ``retrieval_method``).
    parallel : bool
        Run fits in a spawn process pool across spectra.
    n_workers : int or None
        Worker count for the pool (``None`` → executor default).
    sigma : np.ndarray, float or None
        Measurement 1σ passed to each fit (used by OE; weights NLLS).
    update_params : bool
        Warm-start each spectrum's fit from the previous spectrum's successful
        result (per window).  Sequential, so it requires ``parallel=False``.
    max_nfev : int
        NLLS function-evaluation cap (see :func:`build_backend`).

    Returns
    -------
    ResultsTable
        One table for the whole run.
    """
    stream = iter_retrieval(
        spectra, references, params, windows, geometry, retrieval,
        parallel=parallel, n_workers=n_workers, sigma=sigma,
        update_params=update_params, max_nfev=max_nfev,
    )
    return collect_results(stream, windows, params, geometry)
