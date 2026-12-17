"""
The results folder: one directory per run, written by any client.

    <output_dir>/<config stem>_<YYYYmmdd-HHMMSS>/
        config.ini         the config as run, every path resolved to absolute
        results_long.csv   ResultsTable: one row per spectrum × window × parameter
        results_wide.csv   target columns, one row per spectrum, one column per
                           species (gases molec/cm², aerosols g/m²)
        summary.txt        package versions (plumeIR, rfmwrapper, mieEODG, with
                           git commits where known), spectra loaded and
                           fitted, ILS used, convergence and R² per window,
                           final ratio regressions, and with
                           a *PATH window the path check, and the
                           whole-spectrum preprocessing's series-level results
        preprocess.csv  one row per spectrum: the background and
                           registration measured before the fits (when either
                           *PREPROCESS product is not off); solar, the sun
                           fraction, skipped spectra included
        preprocess.npz  the spectra as fitted, hulls, background, sub-band
                           lags: what the preprocessing plots draw
        fits.npz           every fit's measured, model and reference-continuum
                           spectra, per window (M3c), for ``--inspect``, and
                           its parameter covariance, for the error
                           correlation of species fitted in one window
        run.log            written by the client's log handler, not here
        plots/             with ``--save-plots``: final figures (canvas.png,
                           fit_<window>.png, timeseries.png, ratio_<y>_<x>.png)
        plots/frames/      canvas_NNNN.png, the canvas at each redraw (--redraw-interval)

The library writes it (``plumeIR.run``); any client may call these
functions.  Nothing here attaches a log handler (the run does) or draws
anything.

A finished folder is read with :func:`read_results_folder` (config, results
table and stored fits).  The summary's text is :mod:`plumeIR.series.summary`; the
stored fits, :mod:`plumeIR.series.fits`.
"""

from __future__ import annotations

import logging
from collections.abc import Iterable
from dataclasses import dataclass
from datetime import datetime
from pathlib import Path

import pandas as pd

from plumeIR.config.parser import read_config, write_config
from plumeIR.exceptions import ConfigError, ResultsFolderError
from plumeIR.path_tracer import PathReport
from plumeIR.quantities import QuantityTable
from plumeIR.retrieval.results import COL_SPECTRUM, ResultsTable
from plumeIR.series.fits import FitArchive, read_fits
from plumeIR.series.names import (
    ANALYSIS_DIR, CONFIG_NAME, FITS_NAME, LONG_NAME, PREP_NAME, SUMMARY_NAME, WIDE_NAME,
)

logger = logging.getLogger(__name__)



@dataclass(frozen=True)
class RunInfo:
    """
    How a run was executed, for the summary.

    Attributes
    ----------
    config_path : Path or None
        The config file the run was started from (``None`` for a config built
        from data).
    started, finished : datetime
        Wall-clock start (before the reference build) and end.
    parallel : bool
        Whether fits ran in a process pool.
    n_workers : int or None
        Pool size, ``None`` for the executor default.
    stopped : bool
        The run was stopped before every spectrum was fitted.
    """
    config_path: Path | None
    started:     datetime
    finished:    datetime
    parallel:    bool
    n_workers:   int | None
    stopped:     bool = False


def make_results_dir(output_dir: str | Path, name: str,
                 when: datetime | None = None) -> Path:
    """
    Create a new, empty folder for one run.

    Parameters
    ----------
    output_dir : str or Path
        Parent directory; created if missing.
    name : str
        Stem of the folder name, normally the config file's stem.
    when : datetime or None
        Time stamp for the name; now if ``None``.

    Returns
    -------
    Path
        ``<output_dir>/<name>_<YYYYmmdd-HHMMSS>``, with ``_2``, ``_3``, ...
        appended if a run in the same second already took the name.  Never an
        existing folder, so one run cannot overwrite another.
    """
    when = when or datetime.now()
    parent = Path(output_dir).expanduser()
    parent.mkdir(parents=True, exist_ok=True)
    base = f"{name}_{when:%Y%m%d-%H%M%S}"
    candidate, n = parent / base, 1
    while True:
        try:
            candidate.mkdir()
            return candidate
        except FileExistsError:
            n += 1
            candidate = parent / f"{base}_{n}"


def write_resolved_config(raw: dict, results_dir: Path) -> Path:
    """
    Write the config as run into the results folder.

    Parameters
    ----------
    raw : dict
        The raw config with paths already resolved
        (:func:`~plumeIR.config.paths.resolve_config_paths`), so the copy can be
        rerun from where it sits.
    results_dir : Path
        The results folder.

    Returns
    -------
    Path
        The written file.
    """
    path = results_dir / CONFIG_NAME
    write_config(raw, path)
    return path


def observation_table(spectra: Iterable) -> "pd.DataFrame":
    """
    Per-spectrum observation columns for the wide table.

    ``time_utc`` (ISO 8601, every geometry; empty where the zone is
    unknown) and, for solar spectra, ``sun_elev``, ``sun_az``,
    ``sun_sigma_elev``, ``sun_fraction_mir``, ``sun_fraction_nir`` (only the
    ranges the run's windows use),
    ``sun_partial`` (part of the sun out of view), ``sun_below_min`` (only
    where such spectra were fitted) and ``airmass_plane``
    (``1/sin(sun_elev)``, for reference: each gas's own airmass, from its
    slant table, is in the long table); in every geometry, ``obs_temp``,
    ``obs_pres``, ``obs_rh`` where measured: the values each spectrum used,
    from ``obs_log`` at its time or the single values
    (:func:`plumeIR.atmosphere.observer.readings_table`).

    Parameters
    ----------
    spectra : iterable of Spectrum
        The run's spectra as fitted.

    Returns
    -------
    pandas.DataFrame
        Indexed by ``spectrum_id``, as the results tables are.
    """

    from plumeIR.retrieval.run import spectrum_id

    rows = []
    for s in spectra:
        t, sun = getattr(s, "time_utc", None), getattr(s, "sun", None)
        obs = getattr(s, "observer", None)
        if t is None and sun is None and obs is None:
            continue
        row = {COL_SPECTRUM: spectrum_id(s),
               "time_utc": t.isoformat() if t is not None else None}
        if obs is not None:
            row.update({f"obs_{q}": obs.value(q) for q in ("temp", "pres", "rh")
                        if obs.value(q) is not None})
        if sun is not None:
            row.update(sun_elev=sun.elevation, sun_az=sun.azimuth,
                       sun_sigma_elev=sun.sigma_elev,
                       sun_fraction_mir=sun.sun_fraction_mir,
                       sun_fraction_nir=sun.sun_fraction_nir,
                       sun_partial=sun.partial, sun_below_min=sun.below_min,
                       airmass_plane=sun.airmass)
        rows.append(row)
    if not rows:
        return pd.DataFrame()
    table = pd.DataFrame(rows).set_index(COL_SPECTRUM)
    # A range no window uses is NaN throughout (preprocess/sun.py): not written.
    unused = [c for c in table if c.startswith("sun_fraction_")
              and table[c].isna().all()]
    if "sun_below_min" in table and not table["sun_below_min"].any():
        unused.append("sun_below_min")
    if "time_utc" in table and table["time_utc"].isna().all():
        unused.append("time_utc")
    return table.drop(columns=unused)


def write_results(table: ResultsTable, results_dir: Path,
                  tracer: PathReport | None = None,
                  observations: "pd.DataFrame | None" = None) -> tuple[Path, Path]:
    """
    Write the long and wide results tables.

    Parameters
    ----------
    table : ResultsTable
        The run's results (possibly of a stopped run).
    results_dir : Path
        The results folder.
    tracer : PathReport or None
        The path diagnostic (the ``*PATH`` window); its per-spectrum
        implied path is added to the wide table as ``tracer_path_km``.
    observations : pandas.DataFrame or None
        Per-spectrum observation columns (:func:`observation_table`): UTC
        time and, for solar, the sun's elevation and its uncertainty.

    Returns
    -------
    tuple of Path
        ``(long_csv, wide_csv)``.  The wide table holds each species' column
        from the window where it is a declared target (``ResultsTable.wide``),
        and the molecular content of each aerosol (acid and water of a
        solution, ``ResultsTable.aerosol_components``); errors, fixed
        parameters and non-target windows are in the long table.
    """
    long_csv, wide_csv = results_dir / LONG_NAME, results_dir / WIDE_NAME
    table.to_csv(long_csv)
    wide = table.wide()
    xgas = table.xgas()
    if not xgas.empty:            # Xgas of the target ambient gases (solar)
        wide = wide.join(xgas, how="left")
    components = table.aerosol_components()
    if not components.empty:      # acid and water content of the aerosols
        wide = wide.join(components, how="left")
    if tracer is not None and tracer.best is not None:
        wide = wide.join(tracer.per_spectrum(), how="left")
    if observations is not None and not observations.empty:
        wide = wide.join(observations, how="left")
    wide.to_csv(wide_csv)
    return long_csv, wide_csv


def write_preprocess(setup, results_dir: Path) -> list[Path]:
    """
    Write the whole-spectrum preprocessing: ``preprocess.csv`` and ``.npz``.

    Parameters
    ----------
    setup : RunSetup
        Its ``preprocess_report``, ``spectra`` and ``windows`` are written.
    results_dir : Path

    Returns
    -------
    list of Path
        The files written; empty when nothing was measured.  Solar writes
        the table only.
    """
    from plumeIR.preprocess.archive import write_preprocess_archive
    report = getattr(setup, "preprocess_report", None)
    if report is None or not report.measured:
        return []
    path = results_dir / PREP_NAME
    report.table.to_csv(path, index=False)
    written = [path]
    if report.sun:                # solar: numbers only, nothing to draw
        return written
    archive = write_preprocess_archive(
        report, setup.spectra, setup.windows,
        setup.retrieval.geometry_type.name.lower(), results_dir)
    if archive is not None:
        written.append(archive)
    return written


def write_summary(text: str, results_dir: Path) -> Path:
    """
    Write the run summary.

    Parameters
    ----------
    text : str
        From :func:`run_summary`.
    results_dir : Path
        The results folder.

    Returns
    -------
    Path
        The written file.
    """
    path = results_dir / SUMMARY_NAME
    path.write_text(text, encoding="utf-8")
    return path

@dataclass(frozen=True)
class StoredResults:
    """
    A results folder, reopened.

    Attributes
    ----------
    results_dir : Path
    config : dict
        The typed config objects (``build_from_raw``) of the run's
        ``config.ini``: ``'geometry'``, ``'retrieval'``, ``'windows'``,
        ``'plot'``, ...
    table : ResultsTable
        ``results_long.csv``.
    fits : FitArchive or None
        ``fits.npz``; ``None`` only when loaded with ``require_fits=False``
        from a run written before fits were stored (2026-11-12).
    acquired : list of str or None
        Every spectrum acquired, in input order, including those the
        preprocessing skipped (``preprocess.csv``); ``None`` when the folder
        has no such table, where every spectrum acquired was fitted.
    """
    results_dir: Path
    config:  dict
    table:   ResultsTable
    fits:    FitArchive | None
    acquired: list[str] | None = None


def read_results_folder(results_dir: str | Path, *,
                        require_fits: bool = True) -> StoredResults:
    """
    Read a results folder: its config, results table and fits, as stored.

    Nothing is refitted and no reference is built.  The config is rebuilt
    from ``config.ini`` without checking that the files it names (data,
    ``atm_path``, the solar atlas) still exist: nothing reads them again, so
    a folder opens on any machine (developer, 2026-12-09).
    :func:`plumeIR.series.results.load_results` turns it into
    ``SeriesResults``.

    Parameters
    ----------
    results_dir : str or Path
    require_fits : bool
        ``False`` accepts a folder without ``fits.npz`` (a run written
        before fits were stored), with ``fits`` ``None``: enough for the
        composition analysis, which reads the tables, not for inspection.

    Returns
    -------
    StoredResults

    Raises
    ------
    ResultsFolderError
        If the folder or one of its files is missing, its config no longer
        validates with this version, or its table and fits hold different spectra.
    """
    from plumeIR.config.builder import build_from_raw

    results_dir = Path(results_dir).expanduser().resolve()
    if not results_dir.is_dir():
        raise ResultsFolderError(f"Results folder not found: {results_dir}")
    for name in (CONFIG_NAME, LONG_NAME):
        if not (results_dir / name).is_file():
            raise ResultsFolderError(f"{results_dir} is not a complete plumeIR results "
                                 f"folder: {name} is missing")
    fits = read_fits(results_dir) if require_fits or (results_dir / FITS_NAME).is_file() \
        else None
    try:
        config = build_from_raw(read_config(results_dir / CONFIG_NAME),
                                base_dir=results_dir, check_files=False)
    except ConfigError as exc:
        raise ResultsFolderError(f"{results_dir / CONFIG_NAME} no longer builds "
                                 f"with this version of plumeIR: {exc}") from exc
    table = ResultsTable.from_csv(results_dir / LONG_NAME)

    ids = [str(s) for s in table.df[COL_SPECTRUM].drop_duplicates()]
    if fits is not None and ids != fits.spectrum_ids:
        raise ResultsFolderError(
            f"{results_dir}: {LONG_NAME} ({len(ids)} spectra) and {FITS_NAME} "
            f"({len(fits)} spectra) do not hold the same spectra in the same "
            f"order")
    return StoredResults(results_dir=results_dir, config=config, table=table, fits=fits,
                         acquired=read_acquired(results_dir))


def read_acquired(results_dir: Path) -> list[str] | None:
    """
    Every spectrum a series acquired, from ``preprocess.csv``, or ``None``.

    The preprocessing table has a row for every spectrum loaded, those it
    skipped included (solar: too little sun), which the results tables lack.
    """
    path = Path(results_dir) / PREP_NAME
    if not path.is_file():
        return None
    try:
        ids = pd.read_csv(path, usecols=[COL_SPECTRUM], dtype={COL_SPECTRUM: str})
    except (OSError, ValueError) as exc:    # ValueError: every pandas parse error
        logger.warning("%s could not be read; gaps are judged on the fitted spectra "
                       "only: %s", path, exc)
        return None
    return ids[COL_SPECTRUM].tolist()


def read_quantities(stored: "StoredResults") -> QuantityTable:
    """
    Every per-spectrum quantity a results folder holds: its long table, and
    where present the observation columns of ``results_wide.csv``,
    ``preprocess.csv`` and ``analysis/xgas.csv``.

    Parameters
    ----------
    stored : StoredResults
        From :func:`read_results_folder`.
    """
    from plumeIR.analysis.xgas import COL_VISIBLE_LEGACY, XGAS_NAME

    out = QuantityTable.from_table(stored.table, stored.config.get("geometry"))
    folder = Path(stored.results_dir)

    def read(path: Path) -> pd.DataFrame | None:
        if not path.is_file():
            return None
        try:
            return pd.read_csv(path, dtype={COL_SPECTRUM: str})
        except (OSError, ValueError) as exc:      # ValueError: every pandas parse error
            logger.warning("%s could not be read, its quantities are missing: %s", path, exc)
            return None

    wide = read(folder / WIDE_NAME)
    if wide is not None:
        for old, new in COL_VISIBLE_LEGACY.items():
            if old in wide and new not in wide:
                wide = wide.rename(columns={old: new})
        out.add_observations(wide.set_index(COL_SPECTRUM))
    prep = read(folder / PREP_NAME)
    if prep is not None:
        out.add_preprocess(prep)
    xgas = read(folder / ANALYSIS_DIR / XGAS_NAME)
    if xgas is not None:
        out.add_xgas(xgas)
    return out
