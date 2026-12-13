"""
The composition analysis on the command line:

    plumeIR analyse RESULTS_FOLDER [RESULTS_FOLDER ...] [--output-dir DIR] [--width W]
                    [--spectra] [--reference GAS] [--gases GAS ...]
                    [--exclude SPECIES ...] [--min-r2 R2]
                    [--pooled] [--independent-errors] [--no-plots]
                    [--view]

Reads results folders (nothing is refitted) and writes, by default to
``RESULTS_FOLDER/analysis/`` for one folder, or to ``--output-dir`` (required for
several): ``ratios.csv``, ``moving_composition.csv``, ``rank.csv``,
``analysis.txt`` (:mod:`plumeIR.analysis.report`) and the figures
(:mod:`plumeIR.plotting.analysis_report`).  ``--view`` opens the overview page
as a window that steps through the series (:mod:`plumeIR.layouts.overview`).  Several folders are analysed each
on its own and compared (``composition_series.png``, ``analysis_series.png``).

A series can also be analysed as its run finishes: ``plumeIR CONFIG --analyse``
(or ``plumeIR RESULTS_FOLDER --analyse``) calls :func:`run_analysis` with the
default settings, writing to ``RESULTS_FOLDER/analysis/``.

Exit status: 0 on success, 1 on an error (a folder that is not a results
folder, an unknown gas, ...).
"""

from __future__ import annotations

import argparse
import logging
import sys
from pathlib import Path

from plumeIR import __version__
from plumeIR.analysis.report import AnalysisSettings, analyse_folder
from plumeIR.exceptions import PlumeIRError
from plumeIR.series.names import ANALYSIS_DIR

logger = logging.getLogger("plumeIR.cli.analyse")


def build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(
        prog="plumeIR analyse",
        description="Gas composition of the series in plumeIR results "
                    "folders: ratios, molar fractions and their evolution "
                    "(nothing is refitted).")
    p.add_argument("folders", type=Path, nargs="+", metavar="RESULTS_FOLDER",
                   help="results folders (several are analysed each on its own "
                        "and compared)")
    p.add_argument("--output-dir", type=Path, metavar="DIR",
                   help="where to write; default RESULTS_FOLDER/analysis for one folder, "
                        "required for several")
    p.add_argument("--width", type=float, default=AnalysisSettings.width, metavar="W",
                   help="window width, minutes (default %(default)g): the windows of the "
                        "change test and the moving windows and, with --pooled, the "
                        "offsets of the pooled ratio")
    p.add_argument("--spectra", action="store_true",
                   help="--width counts spectra, not minutes")
    p.add_argument("--reference", metavar="GAS",
                   help="gas the ratios are quoted against (default SO2, else the first)")
    p.add_argument("--gases", nargs="+", metavar="GAS",
                   help="gases to analyse (default every target of the series but a solar "
                        "series' path tracer, N2O fitted as an ambient gas)")
    p.add_argument("--exclude", nargs="+", metavar="SPECIES", default=(),
                   help="species to leave out (e.g. WATER where it falls as the plume "
                        "rises); never inferred from the data")
    p.add_argument("--min-r2", type=float, metavar="R2",
                   help="leave out spectra whose target window fitted below this R²")
    p.add_argument("--pooled", action="store_true",
                   help="also the pooled ratio and all-gas fit (an offset per "
                        "window) and block-jackknife errors: for a background that drifts "
                        "with the plume, not a composition that changes")
    p.add_argument("--independent-errors", action="store_true",
                   help="ignore the error correlation of species fitted in one window "
                        "(for comparison with analyses before 2026-11-18)")
    p.add_argument("--min-visible", type=float, default=AnalysisSettings.min_visible,
                   metavar="F", help="solar: least sun fraction of the spectra in the full-sun "
                                     "ratios and Xgas (default %(default)s)")
    p.add_argument("--plume-sigma", type=float, default=AnalysisSettings.plume_sigma,
                   metavar="K", help="solar ΔX: out of plume where the reference gas is "
                                     "below K times its fit error (default %(default)s)")
    p.add_argument("--background-degree", type=int,
                   default=AnalysisSettings.background_degree, metavar="D",
                   help="solar ΔX: degree of the background in time (default %(default)s)")
    p.add_argument("--xgas-color-by", default=AnalysisSettings.xgas_color_by, metavar="WHAT",
                   help="solar Xgas figures: colour points by gas (each gas's own colour), "
                        "window, or a quantity as for --ratio-color-by (default %(default)s)")
    p.add_argument("--ratio-color-by", metavar="WHAT",
                   help="ratio scatter figures: colour points by any quantity 'plumeIR "
                        "--color-by' takes, as retrieved (e.g. N2O, FIT3_atm_temp, FIT1_R2, "
                        "time, sun_fraction, tracer, plume), by species or none "
                        "(default: the run's *PLOT color_by)")
    p.add_argument("--no-plots", action="store_true", help="write the tables only")
    p.add_argument("--view", action="store_true",
                   help="open the overview page in a window, to step through the series' "
                        "windows (one results folder)")
    p.add_argument("--version", action="version", version=f"plumeIR {__version__}")
    return p


def run_analysis(results_dirs: list[str | Path], out_dir: str | Path,
                 settings: AnalysisSettings | None = None, *, plots: bool = True,
                 view: bool = False) -> list[Path]:
    """
    Analyse results folders and write the tables, summary and figures.

    Parameters
    ----------
    results_dirs : list of str or Path
        Finished results folders.
    out_dir : str or Path
        Where to write; created if missing.
    settings : AnalysisSettings or None
        The defaults when ``None``.
    plots : bool
        Write the figures as well as the tables.
    view : bool
        Then open the first series' overview in a window; returns once it is closed.

    Returns
    -------
    list of Path
        The files written; ``analysis.txt`` among them.

    Raises
    ------
    PlumeIRError
        For a folder that is not a results folder, an unknown gas, ...
    """
    settings = settings or AnalysisSettings()
    out_dir = Path(out_dir)
    analyses, paths = analyse_folder(results_dirs, out_dir, settings)
    if plots:
        from plumeIR.layouts.overview import overview_figures
        from plumeIR.plotting.figure_sets import analysis_figures, save_figures
        paths += save_figures({**overview_figures(analyses, settings),
                               **analysis_figures(analyses, settings)}, out_dir)
    logger.info("%d files written to %s", len(paths), out_dir)
    if view:
        from plumeIR.layouts.overview import AnalysisView
        AnalysisView.from_analysis(analyses[0], settings, interactive=True).hold()
    return paths


def main(argv: list[str] | None = None) -> int:
    """
    Entry point of ``plumeIR analyse``.

    Parameters
    ----------
    argv : list of str or None
        Arguments after ``analyse``; ``sys.argv[1:]`` if ``None``.

    Returns
    -------
    int
        Exit status.
    """
    parser = build_parser()
    args = parser.parse_args(argv)
    if not args.width > 0:
        parser.error("--width must be positive")
    if not args.plume_sigma > 0 or args.background_degree < 0:
        parser.error("--plume-sigma must be positive and --background-degree >= 0")
    if len(args.folders) > 1 and args.output_dir is None:
        parser.error("several results folders need --output-dir")
    if args.view and len(args.folders) > 1:
        parser.error("--view shows one results folder")
    for d in args.folders:
        if not d.expanduser().is_dir():
            parser.error(f"{d} is not a folder")
    settings = AnalysisSettings(width=args.width,
                                unit="spectra" if args.spectra else "minutes",
                                reference=args.reference,
                                gases=tuple(args.gases) if args.gases else None,
                                exclude=tuple(args.exclude),
                                min_r2=args.min_r2,
                                pooled=args.pooled,
                                correlated=not args.independent_errors,
                                min_visible=args.min_visible, plume_sigma=args.plume_sigma,
                                background_degree=args.background_degree,
                                xgas_color_by=args.xgas_color_by,
                                ratio_color_by=args.ratio_color_by)
    out_dir = (args.output_dir or args.folders[0] / ANALYSIS_DIR).expanduser().resolve()

    console = logging.StreamHandler(sys.stderr)
    console.setFormatter(logging.Formatter("%(asctime)s %(levelname)-7s %(message)s",
                                           datefmt="%H:%M:%S"))
    root = logging.getLogger("plumeIR")
    previous = root.level
    root.addHandler(console)
    root.setLevel(logging.INFO)
    try:
        run_analysis(args.folders, out_dir, settings, plots=not args.no_plots, view=args.view)
        sys.stdout.write((out_dir / "analysis.txt").read_text(encoding="utf-8"))
        return 0
    except PlumeIRError as exc:
        logger.error("%s: %s", type(exc).__name__, exc)
        return 1
    finally:
        root.removeHandler(console)
        root.setLevel(previous)
