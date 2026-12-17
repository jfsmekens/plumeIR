"""
The run summary (``summary.txt``): a plain-text account of a run, or of a
``--preprocess-only`` run.
"""

from __future__ import annotations

import numpy as np

from plumeIR import __version__
from plumeIR.constants import POSSIBLE_AEROSOLS
from plumeIR.path_tracer import PathReport
from plumeIR.provenance import package_versions
from plumeIR.retrieval.results import COL_R2, COL_SPECTRUM, COL_SUCCESS, COL_WINDOW, ResultsTable
from plumeIR.series.folder import RunInfo
from plumeIR.series.names import FITS_NAME, LONG_NAME, PREP_NAME, WIDE_NAME

def _profile_lines(setup) -> list[str]:
    """The site and observer measurements, and the profile built, if any."""
    from plumeIR.atmosphere.observer import summary_lines as observer_lines
    report = getattr(setup, "preprocess_report", None)
    table = report.table if report is not None and report.measured else None
    lines = observer_lines(setup.geometry, setup.spectra, table)
    record = getattr(setup, "profile", None)
    return lines + (record.summary_lines() if record is not None else [])


def _solar_lines(setup) -> list[str]:
    """The solar line atlas of a solar run: file, SHA-256, citation."""
    if setup.retrieval.geometry_type.name.lower() != "solar":
        return []
    from plumeIR.reference.solar_spectrum import summary_lines
    dry_air = getattr(setup, "dry_air", None)
    return summary_lines() + (dry_air.summary_lines() if dry_air is not None else [])


def preprocess_summary(setup, info: RunInfo) -> str:
    """
    The summary of a ``--preprocess-only`` run: versions, spectra, the ILS and
    the whole-spectrum preprocessing, no fits.

    Parameters
    ----------
    setup : RunSetup
    info : RunInfo
    """
    retrieval = setup.retrieval
    lines = [
        f"plumeIR {__version__} preprocessing summary (no fits)",
        "",
        *(f"{name:<16}{desc}" for name, desc in package_versions().items()),
        "",
        f"config          {info.config_path if info.config_path else '(built from data)'}",
        f"started         {info.started:%Y-%m-%d %H:%M:%S}",
        f"geometry        {retrieval.geometry_type.name.lower()}",
        f"data            {setup.data.data_dir}",
        f"spectra loaded  {setup.n_spectra}",
        f"ILS             max_opd {retrieval.max_opd:.5f} cm, "
        f"apod {retrieval.apod_type!r}, fov a priori {retrieval.fov:g} rad",
        *_profile_lines(setup),
        *_solar_lines(setup),
        "",
    ]
    report = getattr(setup, "preprocess_report", None)
    if report is not None:
        lines += report.summary_lines()
    return "\n".join(lines) + "\n"


def run_summary(setup, table: ResultsTable, info: RunInfo,
                ratios: dict | None = None,
                tracer: PathReport | None = None,
                full_sun_ratios: dict | None = None) -> str:
    """
    A short plain-text account of a run.

    Parameters
    ----------
    setup : RunSetup
        From :func:`plumeIR.series.prepare.prepare_run`.
    table : ResultsTable
        The run's results.
    info : RunInfo
        How it was run.
    ratios : dict or None
        Final ratio regressions, ``(y, x)`` → ``RatioFit`` or ``None``
        (``SeriesResults.final_ratios``), over every fitted spectrum.
    tracer : PathReport or None
        The path diagnostic (:func:`plumeIR.path_tracer.tracer_report`):
        the implied path per window, ambient VMRs and ratio intercepts at
        both paths.
    full_sun_ratios : dict or None
        Solar: the same regressions over the spectra with the whole sun in
        view (not ``sun_partial``), listed beside the others.

    Returns
    -------
    str
        Spectra loaded and fitted, the instrument line shape used, per window
        the convergence count and R² (median and 5th percentile), and the
        final gas ratios.
    """
    df = table.df
    retrieval = setup.retrieval
    n_fitted = df[COL_SPECTRUM].nunique() if len(df) else 0
    seconds = (info.finished - info.started).total_seconds()
    mode = "parallel" if info.parallel else "serial"
    if info.parallel:
        mode += f", {info.n_workers} workers" if info.n_workers else ", default workers"

    lines = [
        f"plumeIR {__version__} run summary",
        "",
        *(f"{name:<16}{desc}" for name, desc in package_versions().items()),
        "",
        f"config          {info.config_path if info.config_path else '(built from data)'}",
        f"started         {info.started:%Y-%m-%d %H:%M:%S}",
        f"finished        {info.finished:%Y-%m-%d %H:%M:%S}  ({seconds:.0f} s)",
        f"geometry        {retrieval.geometry_type.name.lower()}",
        f"method          {retrieval.retrieval_method}, {mode}"
        + (", warm start (update_params)" if retrieval.update_params else ""),
        f"data            {setup.data.data_dir}",
        f"spectra loaded  {setup.n_spectra}",
        f"spectra fitted  {n_fitted}"
        + ("  (stopped before the end)" if info.stopped else ""),
        f"ILS             max_opd {retrieval.max_opd:.5f} cm, "
        f"apod {retrieval.apod_type!r}, fov a priori {retrieval.fov:g} rad"
        + (" (fitted)" if retrieval.fit_fov else " (fixed)"),
        *_profile_lines(setup),
        *_solar_lines(setup),
        "",
    ]
    rows = []
    for label, window in setup.windows.items():
        per_fit = (df[df[COL_WINDOW] == label]
                   .drop_duplicates(COL_SPECTRUM)[[COL_SUCCESS, COL_R2]])
        n = len(per_fit)
        ok = int(per_fit[COL_SUCCESS].sum())
        r2 = per_fit[COL_R2].to_numpy(dtype=float)
        r2 = r2[np.isfinite(r2)]
        rows.append([
            label,
            f"{window.wn_start:g}-{window.wn_stop:g}",
            f"{ok}/{n} ({100.0 * ok / n:.1f}%)" if n else "0/0",
            f"{np.median(r2):.5f}" if r2.size else "-",
            f"{np.percentile(r2, 5):.5f}" if r2.size else "-",
        ])
    lines += _table(["window", "range [cm-1]", "converged", "R2 median", "R2 p5"],
                    rows)
    if ratios:
        rows = []
        listed = [(f"{y}/{x}", fit) for (y, x), fit in ratios.items()]
        listed += [(f"{y}/{x} full sun", fit) for (y, x), fit in (full_sun_ratios or {}).items()]
        for name, fit in listed:
            if fit is None:
                rows.append([name, "", "", "(fewer than 3 points)", "", "", ""])
                continue
            rows.append([name, fit.method, str(fit.n), f"{fit.slope:.6g}",
                         f"{fit.slope_err:.3g}", f"{fit.intercept:.4g}",
                         f"{fit.mswd:.3g}"])
        lines += [""] + _table(["ratio", "method", "n", "slope", "1 sigma",
                                "intercept", "mswd"], rows)
    if tracer is not None:
        lines += [""] + _tracer_lines(tracer, ratios)
    char = getattr(setup, "preprocess_report", None)
    if char is not None and char.measured:
        lines += [""] + char.summary_lines()
    lines += [
        "",
        f"{LONG_NAME:<18}every parameter of every fit, with errors",
        f"{WIDE_NAME:<18}target species per spectrum (gases molec/cm2, aerosols g/m2)",
        f"{FITS_NAME:<18}every fit's spectra, for plumeIR RESULTS_FOLDER --inspect",
    ]
    if char is not None and char.measured:
        what = "sun fraction" if char.sun else "background and registration"
        lines.append(f"{PREP_NAME:<18}{what} per spectrum, measured before the fits")
    return "\n".join(lines) + "\n"


def _tracer_lines(tracer: PathReport, ratios: dict | None) -> list[str]:
    """The path-diagnostic block of the summary."""
    lines = [f"path check      {tracer.tracer} at {tracer.background_ppmv:.4g} ppmv; "
             f"configured pathlength {tracer.configured_km:.4g} km "
             f"(diagnostic only: no fit uses it)"]
    if tracer.best is None:
        where = (f"the {tracer.path_window} window has" if tracer.designated
                 else "no window has")
        return lines + [f"                {where} {tracer.tracer} fitted in "
                        "enough spectra"]
    rows = []
    for label, w in tracer.windows.items():
        talk = (f"{w.crosstalk_gas} {w.crosstalk_r:+.2f}"
                if w.crosstalk_gas else "-")
        rows.append([label + (" *" if label == tracer.best else ""),
                     str(len(w.path_km)), f"{w.median:.3f}",
                     f"{w.quantile(0.05):.3f}-{w.quantile(0.95):.3f}",
                     f"{100 * w.rel_error:.1f}%", talk])
    lines += _table(["window", "n", "path [km]", "p5-p95", "fit error",
                     "r plume gas"], rows)
    why = "the path window" if tracer.designated else "smallest fit error"
    lines += [f"implied path    {tracer.path_km:.3f} km ({tracer.best}, {why}), "
              f"{tracer.ratio:.2f}× the configured path"]
    rows = [[a.window, a.gas, f"{a.configured_ppmv:.4g}", f"{a.implied_ppmv:.4g}"]
            for a in tracer.ambient]
    lines += [""] + _table(["window", "ambient gas", "VMR at pathlength",
                            "VMR at implied path"], rows)
    if ratios:
        rows = []
        for (y, x), fit in ratios.items():
            # A gas's intercept is a column along the path; an aerosol's is a
            # mass, with no mixing ratio.
            if (fit is None or not np.isfinite(fit.intercept)
                    or y in POSSIBLE_AEROSOLS):
                continue
            at_cfg, at_imp = tracer.background_vmr(fit.intercept)
            rows.append([f"{y}/{x}", f"{fit.intercept:.4g}", f"{at_cfg:.4g}",
                         f"{at_imp:.4g}"])
        if rows:
            lines += [""] + _table(["ratio", "intercept [molec/cm2]",
                                    "as VMR at pathlength [ppmv]",
                                    "at implied path [ppmv]"], rows)
    return lines


def _table(header: list[str], rows: list[list[str]], gap: int = 2) -> list[str]:
    """
    Plain-text table: first column left-aligned, the rest right-aligned.

    Column widths come from the widest cell, so no value runs into its
    neighbour (a four-digit spectrum count once did, in ``converged``).

    Parameters
    ----------
    header : list of str
        Column titles.
    rows : list of list of str
        Cell text, one list per row, as long as ``header``.
    gap : int
        Spaces between columns.

    Returns
    -------
    list of str
        The header line followed by one line per row.
    """
    widths = [max(len(cell) for cell in column) for column in zip(header, *rows)]

    def line(cells: list[str]) -> str:
        first = f"{cells[0]:<{widths[0]}}"
        rest = "".join(" " * gap + f"{c:>{w}}" for c, w in zip(cells[1:], widths[1:]))
        return (first + rest).rstrip()

    return [line(header)] + [line(row) for row in rows]
