"""
The plumeIR command line: ``python -m plumeIR CONFIG`` or ``plumeIR CONFIG``.

    plumeIR CONFIG [--parallel] [--workers N] [--output-dir DIR] [--recompute]
                   [--plot] [--save-plots] [--redraw-interval SECONDS] [--inspect]
                   [--analyse [--view]] [--color-by NAME]
    plumeIR RESULTS_FOLDER [--analyse [--view]] [--inspect] [--color-by NAME] [--ratios Y:X ...]
                   [--series NAME ...] [--regression METHOD] [--where COND] [--from TIME]
                   [--to TIME]
    plumeIR analyse RESULTS_FOLDER [RESULTS_FOLDER ...] [options]   (plumeIR.cli.analyse)
    plumeIR plot RESULTS_FOLDER {list,ratio,series,canvas} [...] (plumeIR.cli.plot)
    plumeIR sun CONFIG [--csv FILE]                            (plumeIR.cli.sun)
    plumeIR sounding --lat LAT --lon LON --time TIME [options] (plumeIR.cli.sounding)
    plumeIR example-data [NAME ...] [--to DIR]                (plumeIR.cli.example_data)

Runs the whole retrieval for one config and writes one folder per run
(``plumeIR.series.folder``): the config as run, the long and wide results tables,
every fit (``fits.npz``), a summary (with the final gas ratios of ``*PLOT``)
and the log.

Inspection (M3c, ``plumeIR.layouts.inspector``): ``--inspect`` on a results
folder reopens it — fits, time series and ratios — and steps through its
spectra without refitting (← / →, PgUp / PgDn, Home / End, or click a point).
``--ratios``, ``--series``, ``--regression`` and the filter (``--where``,
``--from``, ``--to``) choose what it shows.
With a config, the run comes first and its folder is inspected at the end.
A ``--plot`` run also turns its window into the inspector when it finishes.

Composition analysis (``plumeIR.analysis``): ``--analyse`` writes the
analysis of the series to ``RESULTS_FOLDER/analysis/`` once its results are
written, with the defaults of ``plumeIR analyse`` (2-minute windows, ratios
against SO2, every target).  It reads the series from its results folder, as
``plumeIR analyse RESULTS_FOLDER`` does afterwards, so the two give the same
files.  On a results folder it analyses the folder.  With ``--inspect`` the
analysis comes first.  A run stopped by Ctrl-C is not analysed, and a
failed analysis is logged and never costs the run's results.

Plotting (``plumeIR.plotting``): ``--plot`` opens a window showing the fits,
target time series and gas ratios, as v2's analysis canvas, and stays open at
the end until closed.  ``--save-plots`` writes a snapshot of the canvas at each
redraw (``plots/frames/``) and the final figures (``plots/``) to the results folder.
Every result enters the series' results as it arrives, but the canvas is redrawn at
most once per ``--redraw-interval`` seconds (default 1) and once at the end:
drawing costs ~0.2 s per redraw and ~0.3 s per frame on the layer canvas,
against ~0.05 s per spectrum for 8 parallel workers, so redrawing every
spectrum made the display, not the fitting, set the pace of a run.  ``0`` redraws after every spectrum, as v2.  ``--save-plots`` without ``--plot``
is the headless mode: figures are written, no window is opened and no GUI
backend is loaded, so it runs on a server without a display.  Only this
process draws, so both work with ``--parallel``.  It is the first client of the library's run interface
(``plumeIR.series.prepare``): ``prepare_run`` → ``stream_run``, read item by item →
``collect_run``.  It attaches the log handlers itself; the library attaches
none.

Ctrl-C stops the run: fits already running finish, the worker pool shuts down,
and what finished is written out as usual.

Exit status: 0 on success, 1 on a configuration, data or reference error or
a failed analysis, 130 when stopped by Ctrl-C.
"""

from __future__ import annotations

import argparse
import logging
import sys
import time
from pathlib import Path

from plumeIR import __version__
from plumeIR.exceptions import InsufficientDataError, PlumeIRError
from plumeIR.quantities import QuantityTable
from plumeIR.regression import RATIO_REGRESSIONS
from plumeIR.series.names import FRAMES_DIR, PLOTS_DIR
from plumeIR.series.results import SeriesResults
from plumeIR.series.run import (
    DEFAULT_OUTPUT_DIR, attach_log_handler, detach_log_handler, build_config, start_run,
)

# Not __name__: under ``python -m`` that is "__main__", outside the 'plumeIR'
# logger tree the handlers are attached to.
logger = logging.getLogger("plumeIR.cli")

_CONSOLE_FORMAT = "%(asctime)s %(levelname)-7s %(message)s"

#: First arguments that start the composition analysis instead of a run.
ANALYSE_COMMANDS = ("analyse", "analyze")


def build_parser() -> argparse.ArgumentParser:
    """
    The command-line parser.

    Returns
    -------
    argparse.ArgumentParser
    """
    p = argparse.ArgumentParser(
        prog="plumeIR",
        description="Retrieve plume gas and aerosol columns from OP-FTIR "
                    "spectra, as set out in a plumeIR config file.",
        epilog="Other commands (each with --help): 'plumeIR plot' plots and 'plumeIR analyse' "
               "analyses results folders, 'plumeIR sun' checks a solar config before fitting, "
               "'plumeIR sounding' downloads a radiosonde profile, 'plumeIR example-data' "
               "the example spectra.",
    )
    p.add_argument("config", type=Path, metavar="CONFIG",
                   help="the .ini config file to run, or with --inspect or "
                        "--analyse a results folder")
    p.add_argument("--parallel", action="store_true",
                   help="fit spectra in a process pool (not with update_params)")
    p.add_argument("--workers", type=int, metavar="N",
                   help="pool size for --parallel (default: one per CPU)")
    p.add_argument("--output-dir", type=Path, default=DEFAULT_OUTPUT_DIR,
                   metavar="DIR",
                   help="parent of the results folder (default: ./%(default)s)")
    p.add_argument("--recompute", action="store_true",
                   help="rebuild the references instead of loading them from cache")
    p.add_argument("--plot", action="store_true",
                   help="show the fits, time series and ratios live in a window")
    p.add_argument("--save-plots", action="store_true",
                   help="write canvas snapshots and final figures to the "
                        "results folder; without --plot no window is opened (headless)")
    p.add_argument("--redraw-interval", type=float, default=1.0, metavar="SECONDS",
                   help="redraw the canvas (and save a frame) at most this often; "
                        "every result still counts. 0 redraws after every "
                        "spectrum (default: %(default)s)")
    p.add_argument("--color-by", metavar="WHAT",
                   help="colour the points of the ratio plots by a target (N2O, plume_temp), any "
                        "window's parameter or fit quality (FIT3_atm_temp, FIT1_R2), time, "
                        "sun_fraction (solar), tracer (layer: the path from *PATH; solar: "
                        "XN2O), plume (the SO2 column, else the first target's), species "
                        "(the y species' own colour) or none; an unknown name lists those "
                        "there are (default: the config's *PLOT color_by)")
    p.add_argument("--inspect", action="store_true",
                   help="step through the fits, time series and ratios of a series in "
                        "a window: a results folder is opened as is, a config is "
                        "run first")
    g = p.add_argument_group("inspector (with --inspect, or --plot once the run is done)")
    g.add_argument("--ratios", nargs="+", default=[], metavar="Y:X",
                   help="ratios to show instead of the config's, e.g. HCl:SO2, or any two "
                        "quantities (give CONFIG before it)")
    g.add_argument("--series", nargs="+", default=[], metavar="NAME",
                   help="quantities of the time series (default: the targets)")
    g.add_argument("--regression", choices=RATIO_REGRESSIONS,
                   help="line of the ratios (default: the config's)")
    g.add_argument("--where", action="append", default=[], metavar="COND",
                   help="show only spectra that meet a condition, e.g. --where 'FIT0_R2>0.9' "
                        "(quote it); repeat to require several")
    g.add_argument("--from", dest="start", metavar="TIME",
                   help="show only spectra from this time, instrument clock: HH:MM[:SS] or "
                        "YYYY-MM-DDTHH:MM[:SS]")
    g.add_argument("--to", dest="stop", metavar="TIME", help="show only spectra to this time")
    p.add_argument("--analyse", "--analyze", action="store_true", dest="analyse",
                   help="write the composition analysis (ratios, molar fractions) "
                        "to RESULTS_FOLDER/analysis/ when the run is done, with the "
                        "defaults of 'plumeIR analyse'; a results folder is analysed "
                        "as is")
    p.add_argument("--view", action="store_true",
                   help="with --analyse: then open the analysis in a window, to step "
                        "through the series' windows")
    p.add_argument("--preprocess-only", action="store_true",
                   help="prepare the run (spectra, references, whole-spectrum "
                        "background and registration, or the sun fraction for "
                        "a solar config) and write preprocess.csv "
                        "and the summary, without fitting: to look at the "
                        "preprocessing before choosing *PREPROCESS modes")
    p.add_argument("--version", action="version", version=f"plumeIR {__version__}")
    return p


def _progress(item) -> str:
    """One line per fitted spectrum: index, time stamp, R² and status per window."""
    parts = [f"{fr.window_label} R2={fr.r2:.4f}{'' if fr.success else ' FAILED'}"
             for fr in item.fits]
    sid = item.fits[0].spectrum_id if item.fits else ""
    return f"[{item.index + 1}/{item.n_spectra}] {sid}  " + "  ".join(parts)


class _Plots:
    """
    The command line's plotting: a live window, saved figures, both or neither.

    A drawing failure is logged and turns plotting off; it never stops the run
    or loses its results.
    """

    def __init__(self, args: argparse.Namespace, setup, results: SeriesResults,
                 results_dir: Path) -> None:
        self.results, self.save = results, args.save_plots
        self.view = None
        self.interval = args.redraw_interval
        self._last_draw = float("-inf")     # monotonic time the last redraw ended
        self.n_frames = 0
        self._drawn_count = -1               # n_received at the last redraw
        self.plots_dir = results_dir / PLOTS_DIR
        self.label = setup.retrieval.geometry_type.name.lower()
        self.canvas = None
        self.titles: dict = {}
        if not (args.plot or args.save_plots):
            return
        # Imported here: a parallel run's workers re-import this module and
        # must not load the plotting stack.
        from plumeIR.layouts.canvas import AnalysisCanvas
        from plumeIR.layouts.view_state import ViewState
        from plumeIR.plotting.fit import window_titles
        self.view = ViewState.for_run(results, setup.plot)
        if args.color_by is not None:
            self.view = self.view.with_color(results, None if _no_color(args.color_by)
                                             else args.color_by)
        self.titles = window_titles(setup.windows)
        self.canvas = AnalysisCanvas(results, self.view, self.titles, label=self.label,
                                     interactive=args.plot)
        if self.save:
            (self.plots_dir / FRAMES_DIR).mkdir(parents=True, exist_ok=True)

    def _failed(self, exc: Exception) -> None:
        logger.error("Plotting failed and is switched off for this run "
                     "(the retrieval continues): %s: %s", type(exc).__name__, exc)
        logger.debug("Plotting failure", exc_info=True)
        self.canvas = None

    def update(self, force: bool = False) -> None:
        """
        Redraw, and save a frame with --save-plots, if the interval has passed.

        The interval runs from the end of the previous redraw, so drawing
        takes at most about draw / (draw + interval) of the main process.
        """
        if self.canvas is None:
            return
        if not force and time.monotonic() - self._last_draw < self.interval:
            return
        try:
            self.canvas.update(self.results, self.view)
            self._drawn_count = self.results.n_received
            if self.save:
                from plumeIR.layouts.canvas import FRAME_DPI
                frame = (self.plots_dir / FRAMES_DIR
                         / f"canvas_{self.results.n_received:04d}.png")
                self.canvas.save(frame, dpi=FRAME_DPI)
                self.n_frames += 1
        except Exception as exc:     # a figure must never cost the results
            self._failed(exc)
        self._last_draw = time.monotonic()

    def finish(self) -> None:
        """Draw the last spectrum (and its frame); write the final figures with --save-plots."""
        if self.results.n_received == 0:
            return
        if self.canvas is not None and self._drawn_count != self.results.n_received:
            self.update(force=True)
        if not self.save:
            return
        try:
            from plumeIR.layouts.canvas import final_figures
            from plumeIR.plotting.figure_sets import save_figures
            written = save_figures(final_figures(self.results, self.view, self.titles,
                                                 self.label), self.plots_dir)
            logger.info("Figures written to %s (%d final, %d frames for %d spectra)",
                        self.plots_dir, len(written), self.n_frames,
                        self.results.n_received)
        except Exception as exc:
            self._failed(exc)

    def close_window(self) -> bool:
        """
        Close the --plot window, if one is open, before the inspector opens.

        Returns
        -------
        bool
            Whether a window was open (the user had not closed it).
        """
        if self.canvas is None or not self.canvas.interactive or self.canvas.closed:
            return False
        self.canvas.close()
        return True


def _save_preprocess_plots(results_dir: Path, table, windows: dict | None = None) -> None:
    """The whole-spectrum preprocessing figures, in ``plots/`` (never fatal)."""
    from plumeIR.preprocess.archive import ARCHIVE_NAME, read_preprocess_archive
    if not (results_dir / ARCHIVE_NAME).is_file():
        return
    try:
        from plumeIR.plotting.figure_sets import preprocess_figures, save_figures
        targets = table.wide() if table is not None and len(table.df) else None
        primary = next((w.targets[0] for w in (windows or {}).values() if w.targets), None)
        written = save_figures(preprocess_figures(read_preprocess_archive(results_dir),
                                                  targets, primary), results_dir / PLOTS_DIR)
        logger.info("Preprocessing figures written to %s (%d)", results_dir / PLOTS_DIR,
                    len(written))
    except Exception as exc:     # a figure must never cost the results
        logger.error("Preprocessing figures not written: %s: %s", type(exc).__name__, exc)


def _no_color(color_by: str | None) -> bool:
    """Whether a ``--color-by`` value names nothing to colour by."""
    return color_by is None or color_by.lower() == "none"


def _inspect_options(args: argparse.Namespace):
    """``InspectOptions`` from the command line."""
    # Imported here, as in _Plots: not for a parallel run's workers.
    from plumeIR.layouts.inspector import InspectOptions
    return InspectOptions(
        color_by=args.color_by, ratios=tuple(args.ratios), series=tuple(args.series),
        regression=args.regression, where=tuple(args.where),
        start=args.start, stop=args.stop)


def inspect(results_dir: Path, options=None) -> int:
    """
    Open a results folder in the inspector and wait until it is closed.

    Parameters
    ----------
    results_dir : Path
        A results folder holding ``fits.npz``.
    options : InspectOptions or None
        What to show, replacing the run's own ``*PLOT`` settings.

    Returns
    -------
    int
        Exit status: 0, or 1 when the folder cannot be reopened.
    """
    from plumeIR.layouts.inspector import Inspector, InspectOptions
    try:
        inspector = Inspector.from_results_dir(results_dir, interactive=True,
                                               options=options or InspectOptions())
    except PlumeIRError as exc:
        logger.error("%s: %s", type(exc).__name__, exc)
        return 1
    logger.info("Inspecting %s (%d spectra): left/right to step, close the "
                "window to exit", results_dir, inspector.n_spectra)
    try:
        inspector.hold()
    except KeyboardInterrupt:
        pass
    finally:
        inspector.close()
    return 0


def analyse(results_dir: Path, plots: bool = True, color_by: str | None = None,
            view: bool = False) -> int:
    """
    Write a results folder's composition analysis to ``RESULTS_FOLDER/analysis/``.

    Parameters
    ----------
    results_dir : Path
        A finished results folder.
    plots : bool
        Write the figures as well as the tables.
    color_by : str or None
        ``--color-by``, for the ratio figures.
    view : bool
        Then open the overview in a window (``--view``).

    Returns
    -------
    int
        Exit status: 0, also when the series holds too few spectra for an
        analysis (logged as a warning, nothing written); 1 when the analysis
        fails.  A failure is logged; the run's own files are never touched.
    """
    from plumeIR.cli.analyse import run_analysis
    from plumeIR.series.names import ANALYSIS_DIR
    from plumeIR.analysis.report import SUMMARY_NAME, AnalysisSettings
    out_dir = results_dir / ANALYSIS_DIR
    try:
        run_analysis([results_dir], out_dir, AnalysisSettings(ratio_color_by=color_by),
                     plots=plots, view=view)
    except InsufficientDataError as exc:
        logger.warning("No composition analysis: %s", exc)
        return 0
    except PlumeIRError as exc:
        logger.error("Composition analysis failed: %s: %s", type(exc).__name__, exc)
        return 1
    except Exception as exc:     # an analysis must never cost the run's results
        logger.error("Composition analysis failed: %s: %s", type(exc).__name__, exc)
        logger.debug("Analysis failure", exc_info=True)
        return 1
    for line in (out_dir / SUMMARY_NAME).read_text(encoding="utf-8").rstrip().splitlines():
        logger.info(line)
    return 0


def run(args: argparse.Namespace) -> int:
    """
    Execute one run from parsed arguments: :func:`plumeIR.series.run.start_run`
    fed to the live canvas, then the figures, analysis and inspector asked for.

    Parameters
    ----------
    args : argparse.Namespace
        From :func:`build_parser`.

    Returns
    -------
    int
        Exit status.
    """
    # Validate before creating anything on disk, so a typo leaves no folder.
    rc = build_config(args.config)
    if not _no_color(args.color_by) or args.ratios or args.series or args.where:
        cfg = rc.built
        labels = [w.label for w in cfg["windows"]]
        _inspect_options(args).check(QuantityTable.for_windows(
            dict(zip(labels, cfg["windows"])), dict(zip(labels, cfg["params"])),
            cfg["geometry"]))

    session = start_run(rc, output_dir=args.output_dir, parallel=args.parallel,
                        n_workers=args.workers, recompute=args.recompute,
                        preprocess_only=args.preprocess_only)
    results_dir = session.results_dir
    try:
        if args.preprocess_only:
            session.finish()
            if args.save_plots:
                _save_preprocess_plots(results_dir, None)
            logger.info("Preprocessing written to %s (no fits: --preprocess-only)", results_dir)
            return 0
        plots = _Plots(args, session.setup, session.results, results_dir)
        try:
            for item in session:
                logger.info(_progress(item))
                plots.update()
        except KeyboardInterrupt:
            logger.warning("Interrupted: stopping the run")
            session.stop()
        results = session.finish()
        if args.save_plots:
            _save_preprocess_plots(results_dir, results.table, session.setup.windows)
        plots.finish()
        if session.stopped:
            if args.analyse:
                logger.info("Run stopped: not analysed (plumeIR analyse %s "
                            "analyses what finished)", results_dir)
            return 130
        status = analyse(results_dir, color_by=args.color_by, view=args.view) if args.analyse else 0
        # A --plot window becomes the inspector once the run is done, unless
        # the user closed it during the run.
        if plots.close_window() or args.inspect:
            return inspect(results_dir, _inspect_options(args)) or status
        return status
    except PlumeIRError as exc:
        logger.error("%s: %s", type(exc).__name__, exc)
        return 1
    finally:
        session.close()


def main(argv: list[str] | None = None) -> int:
    """
    Entry point of ``python -m plumeIR`` and the ``plumeIR`` console script.

    Parameters
    ----------
    argv : list of str or None
        Arguments without the program name; ``sys.argv[1:]`` if ``None``.

    Returns
    -------
    int
        Exit status.
    """
    argv = sys.argv[1:] if argv is None else list(argv)
    # ``plumeIR analyse ...``: the composition analysis of finished series.  A
    # config file named "analyse" in the working directory keeps its meaning.
    if argv and argv[0] in ANALYSE_COMMANDS and not Path(argv[0]).exists():
        from plumeIR.cli.analyse import main as analyse_main
        return analyse_main(argv[1:])
    # ``plumeIR plot RESULTS_FOLDER ...``: plots of a finished series.
    if argv and argv[0] == "plot" and not Path(argv[0]).exists():
        from plumeIR.cli.plot import main as plot_main
        return plot_main(argv[1:])
    # ``plumeIR sun CONFIG``: check a solar config before fitting.
    if argv and argv[0] == "sun" and not Path(argv[0]).exists():
        from plumeIR.cli.sun import main as sun_main
        return sun_main(argv[1:])
    # ``plumeIR sounding ...``: fetch the sounding a run would use.
    if argv and argv[0] == "sounding" and not Path(argv[0]).exists():
        from plumeIR.cli.sounding import main as sounding_main
        return sounding_main(argv[1:])
    # ``plumeIR example-data NAME``: download an example dataset.
    if argv and argv[0] == "example-data" and not Path(argv[0]).exists():
        from plumeIR.cli.example_data import main as example_data_main
        return example_data_main(argv[1:])
    parser = build_parser()
    args = parser.parse_args(argv)
    if args.workers is not None and not args.parallel:
        parser.error("--workers requires --parallel")
    if args.workers is not None and args.workers < 1:
        parser.error("--workers must be at least 1")
    if args.redraw_interval < 0:
        parser.error("--redraw-interval must be 0 or more seconds")
    if args.preprocess_only and (args.plot or args.inspect or args.analyse):
        parser.error("--preprocess-only fits nothing: it does not combine with "
                     "--plot, --inspect or --analyse (--save-plots writes its "
                     "figures)")
    view = [flag for flag, on in (
        ("--ratios", args.ratios), ("--series", args.series), ("--regression", args.regression),
        ("--where", args.where), ("--from", args.start), ("--to", args.stop)) if on]
    if view and not (args.inspect or args.plot):
        parser.error(f"{', '.join(view)}: for the inspector, so only with --inspect or --plot "
                     f"(figures of a results folder: 'plumeIR plot')")
    if args.view and not args.analyse:
        parser.error("--view shows the composition analysis, so only with --analyse")
    is_folder = args.config.expanduser().is_dir()
    if is_folder and not (args.inspect or args.analyse):
        parser.error(f"{args.config} is a folder: add --inspect to open a "
                     f"results folder or --analyse to analyse it, use 'plumeIR plot' "
                     f"to plot it, or give a config file to run")
    if is_folder:
        run_flags = [flag for flag, on in (
            ("--parallel", args.parallel), ("--plot", args.plot),
            ("--save-plots", args.save_plots), ("--recompute", args.recompute),
            ("--preprocess-only", args.preprocess_only))
            if on]
        if run_flags:
            parser.error(f"{', '.join(run_flags)} apply to a run, not to "
                         f"a results folder")

    console = logging.StreamHandler(sys.stderr)
    levels = attach_log_handler(console, logging.INFO, _CONSOLE_FORMAT)
    try:
        if is_folder:
            results_dir = args.config.expanduser().resolve()
            status = analyse(results_dir, color_by=args.color_by, view=args.view) if args.analyse else 0
            if args.inspect:
                return inspect(results_dir, _inspect_options(args)) or status
            return status
        return run(args)
    except PlumeIRError as exc:
        # Config errors, raised before the results folder exists.
        logger.error("%s: %s", type(exc).__name__, exc)
        return 1
    finally:
        detach_log_handler(console, levels)


if __name__ == "__main__":
    sys.exit(main())
