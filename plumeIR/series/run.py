"""
A whole run, as a library call: results folder, log, fits, summary.

    results = plumeIR.run("layer.ini", parallel=True)      # -> SeriesResults

or step by step, for a live display or a GUI:

    session = plumeIR.start_run("layer.ini", parallel=True)
    for item in session:              # one SpectrumFits per spectrum
        ...                           # session.results holds the series so far
        if enough:
            session.stop()            # fits in flight are dropped
    results = session.finish()        # tables, fits and summary written

The command line (``plumeIR CONFIG``) is this plus a live canvas, saved
figures, the analysis and the inspector.  With ``save=True`` (the default) a
run writes the results folder the command line writes
(:mod:`plumeIR.series.folder`): ``config.ini``, ``run.log``, the result tables,
``fits.npz``, the preprocessing files and ``summary.txt``.  ``save=False``
writes nothing and keeps everything in the returned
:class:`~plumeIR.series.results.SeriesResults`.

Moved from ``__main__.py::run`` on 2026-12-09; the files written are unchanged.
"""

from __future__ import annotations

import logging
import multiprocessing
from collections.abc import Iterator
from datetime import datetime
from pathlib import Path

from plumeIR import __version__
from plumeIR.config.objects import SolarGeometry
from plumeIR.exceptions import ConfigError, PlumeIRError
from plumeIR.path_tracer import tracer_report
from plumeIR.provenance import package_versions
from plumeIR.reference.solar_spectrum import locate_solar_spectrum
from plumeIR.rfm_setup import require_rfm
from plumeIR.series.fits import write_fits
from plumeIR.series.folder import (
    RunInfo, make_results_dir, observation_table, write_preprocess,
    write_resolved_config, write_results, write_summary,
)
from plumeIR.series.names import LOG_NAME
from plumeIR.series.prepare import (
    RunConfig, RunSetup, build_config, collect_run, prepare_run, stream_run,
)
from plumeIR.series.results import SeriesResults
from plumeIR.series.summary import preprocess_summary, run_summary

logger = logging.getLogger(__name__)

#: Where :func:`run` writes results folders unless told otherwise.
DEFAULT_OUTPUT_DIR = Path("plumeIR_results")

#: Loggers whose records reach a run's log.  The companion packages log RFM
#: and Mie progress and failures, which belong in the record of the run.
LOGGERS = ("plumeIR", "rfmwrapper", "mieEODG")

#: Format of ``run.log``.
LOG_FORMAT = "%(asctime)s %(levelname)-7s %(name)s: %(message)s"


# =============================================================================
# Log handlers
# =============================================================================

class _PassOn(logging.Handler):
    """
    Pass a logger's records on to its ancestors' handlers, from a level up.

    Stands in for propagation while :func:`attach_log_handler` holds the
    logger open to DEBUG: the ancestors' handlers (a script's
    ``logging.basicConfig``, a notebook's console) receive what they did
    before the run, not its DEBUG records.  Walks the ancestors as
    ``Logger.callHandlers`` does, without its last-resort handler: the
    logger's own handlers (``NullHandler`` at least) already count as found.
    """

    def __init__(self, logger: logging.Logger, level: int) -> None:
        super().__init__(level)
        self._parent = logger.parent

    def emit(self, record: logging.LogRecord) -> None:
        node = self._parent
        while node is not None:
            for handler in node.handlers:
                if record.levelno >= handler.level:
                    handler.handle(record)
            if not node.propagate:
                break
            node = node.parent


def attach_log_handler(handler: logging.Handler, level: int, fmt: str) -> dict[str, tuple]:
    """
    Attach one handler to every logger in :data:`LOGGERS`.

    The loggers are opened to DEBUG so the handler's own level decides what
    passes.  Propagation to the loggers' ancestors is replaced, for as long
    as the handler is attached, by a handler that passes on only records at
    or above each logger's previous effective level: handlers the caller set
    up (``logging.basicConfig(level=logging.INFO)``) see what they saw
    before, not the run's DEBUG records.

    Returns
    -------
    dict[str, tuple]
        Per logger, its previous level, propagation and the stand-in handler
        (``None`` when it did not propagate), for :func:`detach_log_handler`.
    """
    handler.setLevel(level)
    handler.setFormatter(logging.Formatter(fmt, datefmt="%H:%M:%S"))
    previous = {}
    for name in LOGGERS:
        lg = logging.getLogger(name)
        pass_on = _PassOn(lg, lg.getEffectiveLevel()) if lg.propagate else None
        previous[name] = (lg.level, lg.propagate, pass_on)
        if pass_on is not None:
            lg.addHandler(pass_on)
            lg.propagate = False
        lg.setLevel(logging.DEBUG)
        lg.addHandler(handler)
    return previous


def detach_log_handler(handler: logging.Handler, previous: dict[str, tuple]) -> None:
    """Remove and close a handler, and restore what attaching it changed."""
    for name in LOGGERS:
        lg = logging.getLogger(name)
        lg.removeHandler(handler)
        level, propagate, pass_on = previous[name]
        if pass_on is not None:
            lg.removeHandler(pass_on)
        lg.setLevel(level)
        lg.propagate = propagate
    handler.close()


# =============================================================================
# The config of a run
# =============================================================================

def _in_worker() -> bool:
    """
    Whether this process is a spawned worker, also while it is still
    re-importing the main script (before ``parent_process`` is set; the same
    flag as ``multiprocessing.spawn``'s own check).
    """
    return (multiprocessing.parent_process() is not None
            or getattr(multiprocessing.current_process(), "_inheriting", False))


def _check_can_run(cfg: dict, parallel: bool) -> None:
    """Everything a run needs before it creates its folder."""
    if parallel and cfg["retrieval"].update_params:
        raise ConfigError("update_params (warm start from the previous spectrum) is "
                          "sequential: run without --parallel, or set "
                          "update_params: False")
    if parallel and _in_worker():
        # A spawned worker re-imports the script that started the pool; a
        # script without the guard would start a pool from every worker.
        raise PlumeIRError(
            "A parallel run was started inside a worker process: the script that "
            "calls plumeIR.run(..., parallel=True) must do so under "
            "'if __name__ == \"__main__\":' (macOS and Windows start workers by "
            "re-importing it)")
    # RFM is not distributed with plumeIR: fail here, with the steps to get
    # it, rather than inside the reference build (and before the results folder).
    require_rfm()
    # So is the solar atlas, which every solar fit needs.
    if isinstance(cfg["geometry"], SolarGeometry):
        locate_solar_spectrum()


# =============================================================================
# A run in progress
# =============================================================================

class RunSession:
    """
    A run in progress: iterate to fit, :meth:`stop` to stop, :meth:`finish`
    for the results.  Made by :func:`start_run`.

    Attributes
    ----------
    setup : RunSetup
        Everything before the first fit (references, spectra).
    results : SeriesResults
        The series so far, fed with each spectrum as it finishes.
    results_dir : Path or None
        The results folder, or ``None`` with ``save=False``.
    items : list of SpectrumFits
        Every spectrum fitted so far, in arrival order.
    stopped : bool
        Whether :meth:`stop` was called.
    """

    def __init__(self, run_config: RunConfig, setup: RunSetup, results: SeriesResults,
                 results_dir: Path | None, started: datetime, log: tuple | None,
                 *, parallel: bool, n_workers: int | None, sigma, preprocess_only: bool,
                 analyse: bool = False):
        self.run_config = run_config
        self.setup = setup
        self.results = results
        self.results_dir = results_dir
        self.items: list = []
        self.stopped = False
        self.preprocess_only = preprocess_only
        self.analyse = analyse
        self._started = started
        self._log = log
        self._parallel, self._n_workers = parallel, n_workers
        self._stream = None if preprocess_only else stream_run(
            setup, parallel=parallel, n_workers=n_workers, sigma=sigma)
        self._finished = False

    def __iter__(self) -> Iterator:
        """Each spectrum's ``SpectrumFits`` as it finishes (completion order)."""
        if self._stream is None:
            return
        try:
            for item in self._stream:
                self.items.append(item)
                self.results.add(item)
                yield item
                if self.stopped:
                    return
        except BaseException:
            self._stream.close()
            raise

    def stop(self) -> None:
        """
        Stop fitting: no further spectrum is yielded and the worker pool shuts
        down.  :meth:`finish` then writes what finished.
        """
        self.stopped = True
        if self._stream is not None:
            self._stream.close()

    def close(self) -> None:
        """
        Release the run: stop fitting if it has not finished, and detach its
        log file.  Results not yet written by :meth:`finish` are not written.
        Whatever a client logs between :meth:`finish` and here (figures, an
        analysis) still reaches ``run.log``.
        """
        if self._stream is not None:
            self._stream.close()
        self._release_log()
        self._finished = True

    def _release_log(self) -> None:
        if self._log is not None:
            detach_log_handler(*self._log)
            self._log = None

    def __enter__(self) -> "RunSession":
        return self

    def __exit__(self, exc_type, exc, tb) -> None:
        if exc_type is None and not self._finished:
            self.finish()
        self.close()

    def finish(self) -> SeriesResults:
        """
        Collect what finished and, with ``save``, write the results folder.
        The log file stays attached until :meth:`close`.

        Returns
        -------
        SeriesResults
            With :attr:`~SeriesResults.table`, :attr:`~SeriesResults.summary`
            and :attr:`~SeriesResults.results_dir` set.

        Raises
        ------
        RuntimeError
            If the session was already finished or closed.
        """
        if self._finished:
            raise RuntimeError("This run session is already finished")
        try:
            return self._preprocess_only() if self.preprocess_only else self._finish()
        finally:
            if self._stream is not None:
                self._stream.close()
            self._finished = True

    def _info(self, **kw) -> RunInfo:
        return RunInfo(config_path=self.run_config.path, started=self._started,
                       finished=datetime.now(), **kw)

    def _preprocess_only(self) -> SeriesResults:
        setup, out = self.setup, self.results_dir
        summary = preprocess_summary(setup, self._info(
            parallel=False, n_workers=None, stopped=False))
        if out is not None:
            write_preprocess(setup, out)
            write_summary(summary, out)
        for line in summary.rstrip().splitlines():
            logger.info(line)
        self.results.summary = summary
        return self.results

    def _finish(self) -> SeriesResults:
        setup, out, items = self.setup, self.results_dir, self.items
        table = collect_run(setup, items)
        tracer = tracer_report(table, setup.windows, setup.params, setup.geometry)
        if out is not None:
            write_results(table, out, tracer, observation_table(setup.spectra))
            write_preprocess(setup, out)
            try:
                write_fits(items, out)
            except OSError as exc:      # the tables are written; only inspection is lost
                logger.error("Could not write the fits for inspection: %s", exc)
        info = self._info(parallel=self._parallel, n_workers=self._n_workers,
                          stopped=self.stopped or len(items) < setup.n_spectra)
        summary = run_summary(setup, table, info, self.results.final_ratios(), tracer,
                              full_sun_ratios(setup, items))
        if out is not None:
            write_summary(summary, out)
        for line in summary.rstrip().splitlines():
            logger.info(line)
        self.results.table = table
        self.results.summary = summary
        if out is not None:
            logger.info("Results written to %s", out)
        if self.analyse and not info.stopped:
            self.results.analysis = analyse_after_run(out)
        return self.results


def analyse_after_run(results_dir: Path):
    """
    The composition analysis of a finished run, written to
    ``RESULTS_FOLDER/analysis/`` (tables and summary, no figures).

    Returns
    -------
    SeriesAnalysis or None
        ``None`` for a series too short to analyse (a warning is logged).
    """
    from plumeIR.analysis.report import analyse_folder
    from plumeIR.exceptions import InsufficientDataError

    try:
        analyses, _ = analyse_folder(results_dir)
    except InsufficientDataError as exc:
        logger.warning("No composition analysis: %s", exc)
        return None
    return analyses[0]


def full_sun_ratios(setup: RunSetup, items: list) -> dict | None:
    """
    The final ratios over the spectra with the whole sun in view (solar).

    Returns
    -------
    dict or None
        ``{(y, x): RatioFit}``; ``None`` when no spectrum has part of the sun
        out of view.
    """
    suns = [getattr(item.spectrum, "sun", None) for item in items]
    if not any(sun is not None and sun.partial for sun in suns):
        return None
    results = SeriesResults.for_setup(setup)
    for item, sun in zip(items, suns):
        if not sun.partial:
            results.add(item)
    return results.final_ratios()


def start_run(
    config: str | Path | dict | RunConfig,
    *,
    output_dir: str | Path = DEFAULT_OUTPUT_DIR,
    save: bool = True,
    parallel: bool = False,
    n_workers: int | None = None,
    recompute: bool = False,
    cache_dir: str | Path | None = None,
    sigma=None,
    preprocess_only: bool = False,
    analyse: bool = False,
) -> RunSession:
    """
    Prepare a run (spectra, references) and return it ready to fit.

    Parameters
    ----------
    config : str, Path, dict or RunConfig
        A config file, a dict in :func:`~plumeIR.config.parser.read_config`'s
        layout, or :func:`build_config`'s result.
    output_dir : str or Path
        Parent of the results folder, ``<config stem>_<YYYYmmdd-HHMMSS>``.
    save : bool
        Write the results folder and its ``run.log``.  ``False`` writes
        nothing.
    parallel : bool
        Fit spectra in a spawn process pool.  From a script, call this under
        ``if __name__ == "__main__":``.
    n_workers : int or None
        Worker count for the pool.
    recompute : bool
        Ignore cached references and rebuild them.
    cache_dir : str, Path or None
        Reference cache directory (overrides the model/default location).
    sigma : np.ndarray, float or None
        Measurement 1σ passed to each fit (used by OE; weights NLLS).
    preprocess_only : bool
        Prepare and write the preprocessing products only: iterating yields
        nothing, :meth:`RunSession.finish` writes ``preprocess.csv``,
        ``preprocess.npz`` and the summary.
    analyse : bool
        After a run that was not stopped, write its composition analysis to
        ``RESULTS_FOLDER/analysis/`` (tables and summary; figures are the
        plotting package's) and keep it as ``results.analysis``.  Needs
        ``save``.

    Returns
    -------
    RunSession

    Raises
    ------
    ConfigError
        If the config does not validate, or asks for a parallel run with
        ``update_params``.  Raised before anything is written.
    PlumeIRError
        Without RFM or (solar) the solar atlas, also before anything is
        written; a parallel run started inside a worker process; or from
        preparing the run (no spectra, a reference that cannot be built).
    """
    rc = build_config(config)
    if analyse and not save:
        raise ConfigError("analyse reads the results folder: it needs save=True")
    _check_can_run(rc.built, parallel)

    started = datetime.now()
    results_dir, log = None, None
    if save:
        results_dir = make_results_dir(output_dir, rc.name, started)
        handler = logging.FileHandler(results_dir / LOG_NAME, encoding="utf-8")
        log = (handler, attach_log_handler(handler, logging.DEBUG, LOG_FORMAT))
    try:
        logger.info("plumeIR %s, config %s", __version__, rc.path or "(a dict)")
        logger.info("Packages: %s", ", ".join(
            f"{name} {desc}" for name, desc in package_versions().items()))
        if results_dir is not None:
            logger.info("Results folder %s", results_dir)
            write_resolved_config(rc.raw, results_dir)
        setup = prepare_run(rc.built, recompute=recompute, cache_dir=cache_dir)
        results = SeriesResults.for_setup(setup)
        results.results_dir = results_dir
        results.config = rc.built
    except BaseException:
        if log is not None:
            detach_log_handler(*log)
        raise
    return RunSession(rc, setup, results, results_dir, started, log,
                      parallel=parallel, n_workers=n_workers, sigma=sigma,
                      preprocess_only=preprocess_only, analyse=analyse)


def run(config: str | Path | dict | RunConfig, **kwargs) -> SeriesResults:
    """
    Run a series from its config, to the end.

    Parameters
    ----------
    config : str, Path, dict or RunConfig
        As :func:`start_run`.
    **kwargs
        As :func:`start_run`: ``output_dir``, ``save`` (default True),
        ``parallel``, ``n_workers``, ``recompute``, ``cache_dir``, ``sigma``,
        ``preprocess_only``, ``analyse``.

    Raises
    ------
    PlumeIRError
        As :func:`start_run`; with ``analyse``, an analysis that fails for
        another reason than a too-short series, after the results folder is
        written (reopen it with :func:`~plumeIR.series.results.load_results`).

    Returns
    -------
    SeriesResults
        Columns, ratios, every fit, the long table (:attr:`~SeriesResults.table`),
        the summary text and the results folder (``None`` with ``save=False``).
        Interrupted (Ctrl-C), the spectra that finished are written and
        returned, with ``stopped`` in the summary.
    """
    session = start_run(config, **kwargs)
    try:
        try:
            for _ in session:
                pass
        except KeyboardInterrupt:
            logger.warning("Interrupted: stopping the run")
            session.stop()
        return session.finish()
    finally:
        session.close()
