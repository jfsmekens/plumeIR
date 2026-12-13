"""
``plumeIR plot``: plots of a finished series, from its results folder.

    plumeIR plot RESULTS_FOLDER list
    plumeIR plot RESULTS_FOLDER ratio  HCl:SO2 [CO:SO2 ...] [options]
    plumeIR plot RESULTS_FOLDER series [SO2 FIT0_shift ...] [options]
    plumeIR plot RESULTS_FOLDER fit    [FIT0 ...] [--spectrum N|ID|TIME] [options]
    plumeIR plot RESULTS_FOLDER canvas                      [options]

Draws what the retrieval stored, with at most one simple line through the
points, into ``RESULTS_FOLDER/plots/``.  Whether a ratio changes along the
series comes from ``plumeIR analyse``.  Names of quantities:
``plumeIR.quantities``.
"""

from __future__ import annotations

import argparse
import logging
import re
from collections.abc import Sequence
from pathlib import Path

import numpy as np
import pandas as pd

from plumeIR.constants import PLOT_COLORS
from plumeIR.plotting.style import PANEL_SIZE, style_context
from plumeIR.exceptions import PlumeIRError
from plumeIR.labels import plain
from plumeIR.series.names import PLOTS_DIR
from plumeIR.series.fits import error_correlation
from plumeIR.series.folder import StoredResults, read_quantities, read_results_folder
from plumeIR.plotting.coloring import PointColors, point_colors
from plumeIR.plotting.quantity_plots import (
    PlotOptions, fit_line, same_units,
)
from plumeIR.plotting import series as series_plots
from plumeIR.plotting.scatter import describe_fit, plot_scatter
from plumeIR.regression import RATIO_REGRESSIONS
from plumeIR.quantities import SPECIES, Quantity, QuantityError, QuantityTable, split_pair
from plumeIR.retrieval.results import COL_SPECTRUM
from plumeIR.selection import Selection, select_spectra

logger = logging.getLogger(__name__)

FORMATS: tuple[str, ...] = ("png", "pdf", "svg")


def build_parser() -> argparse.ArgumentParser:
    """Arguments of ``plumeIR plot``."""
    p = argparse.ArgumentParser(
        prog="plumeIR plot",
        description="Plot a finished series from its results folder: any quantities against "
                    "each other or against time. Nothing is fitted again.")
    p.add_argument("results_dir", type=Path, metavar="RESULTS_FOLDER")
    sub = p.add_subparsers(dest="what", required=True,
                           metavar="{list,ratio,series,fit,canvas}")

    out = argparse.ArgumentParser(add_help=False)
    out.add_argument("--output-dir", type=Path, metavar="DIR",
                     help=f"where to write (default RESULTS_FOLDER/{PLOTS_DIR})")
    out.add_argument("--color-by", metavar="NAME",
                     help="colour the points by a quantity (default: one colour)")

    select = argparse.ArgumentParser(add_help=False)
    select.add_argument("--where", action="append", default=[], metavar="COND",
                        help="only spectra that meet a condition, e.g. --where 'FIT0_R2>0.9' "
                             "(quote it: < and > mean something to the shell); repeat to "
                             "require several")
    select.add_argument("--from", dest="start", metavar="TIME",
                        help="from this time, instrument clock: HH:MM[:SS] or "
                             "YYYY-MM-DDTHH:MM[:SS]")
    select.add_argument("--to", dest="stop", metavar="TIME", help="to this time")

    common = argparse.ArgumentParser(add_help=False, parents=[select])
    common.add_argument("--color-range", nargs=2, type=float, metavar=("LO", "HI"),
                        help="ends of the colour scale (default: the 2nd-98th percentiles)")
    common.add_argument("--errors", action=argparse.BooleanOptionalAction,
                        help="draw 1 sigma fit errors (default: on)")
    common.add_argument("--show", action="store_true", help="also open a window")
    common.add_argument("--format", choices=FORMATS, default="png",
                        help="of the figures (default %(default)s)")
    common.add_argument("--csv", action="store_true", help="also write the points plotted")

    reg = argparse.ArgumentParser(add_help=False)
    reg.add_argument("--regression", choices=(*RATIO_REGRESSIONS, "none"),
                     help="line through the points")

    sub.add_parser("list", help="the names of the series' quantities",
                   description="List the quantities of the series, by name.")
    r = sub.add_parser("ratio", parents=[out, common, reg],
                       help="one quantity against another",
                       description="One scatter plot per pair. Two species get a line (ODR).")
    r.add_argument("pairs", nargs="+", metavar="Y:X",
                   help="e.g. HCl:SO2, or any two quantities (FIT1_fov:FIT1_shift)")
    s = sub.add_parser("series", parents=[out, common], help="quantities against time",
                       description="Stacked panels against time, one per name.")
    s.add_argument("names", nargs="*", metavar="NAME",
                   help="quantities (default: the targets, R2 and the sun fraction)")
    s.add_argument("--overlay", action="store_true", help="one panel (same units only)")
    s.add_argument("--no-join", dest="join", action="store_false",
                   help="points only, without the faint line joining consecutive "
                        "spectra (which breaks at pauses and at spectra not drawn)")
    s.add_argument("--utc", action="store_true", help="UTC time axis")
    f = sub.add_parser("fit", help="one spectrum's fit, one figure per window",
                       description="One spectrum's fit in each window: the measured and model "
                                   "spectra and the residual.")
    f.add_argument("windows", nargs="*", metavar="WINDOW",
                   help="window labels, e.g. FIT0 PATH (default: every window)")
    f.add_argument("--spectrum", default="-1", metavar="N|ID|TIME",
                   help="the spectrum: its number (1 the first, -1 the last), its id as "
                        "stored, or a time on the instrument clock (HH:MM[:SS]), which "
                        "picks the nearest (default: the last)")
    f.add_argument("--output-dir", type=Path, metavar="DIR",
                   help=f"where to write (default RESULTS_FOLDER/{PLOTS_DIR})")
    f.add_argument("--show", action="store_true", help="also open a window")
    f.add_argument("--format", choices=FORMATS, default="png",
                   help="of the figures (default %(default)s)")
    sub.add_parser("canvas", parents=[out, select, reg], help="the final figures of --save-plots",
                   description="Write the figures a run writes with --save-plots, including "
                               "the config's *PLOT ratios.")
    return p


# =============================================================================
# Parts
# =============================================================================

class _Series:
    """A results folder, its quantities, and the spectra selected."""

    def __init__(self, stored: StoredResults, args: argparse.Namespace) -> None:
        self.stored = stored
        self.quantities = read_quantities(stored)
        self.all_ids = [str(s) for s in stored.table.df[COL_SPECTRUM].drop_duplicates()]
        self.selection: Selection = select_spectra(
            self.quantities, self.all_ids, getattr(args, "where", ()),
            getattr(args, "start", None), getattr(args, "stop", None))
        self.ids = [i for i, k in zip(self.all_ids, self.selection.keep) if k]

    def colors(self, name: str | None,
               limits: tuple[float, float] | None) -> tuple[PointColors | None, Quantity | None]:
        """Colours of the spectra selected, and the quantity they show."""
        if name in (None, SPECIES):
            if limits is not None:
                raise PlumeIRError("--color-range needs a quantity to colour by (--color-by)")
            return None, None
        q = self.quantities.resolve(name, self.ids)
        colors = point_colors(q, limits)
        if colors is None:
            logger.warning("no spectrum selected has %s: drawn in one colour", q.name)
        return colors, q

    def correlation(self, x: Quantity, y: Quantity) -> np.ndarray | float:
        """Correlation of two columns' errors, where one window fitted both."""
        return error_correlation(self.stored.fits, x, y, self.ids)


def _slug(name: str) -> str:
    """A quantity's name in a file name."""
    return re.sub(r"[^\w-]", "_", name)


def _stem(*parts: str, color_by: str | None) -> str:
    return "_".join(map(_slug, parts)) + (f"_by_{_slug(color_by)}" if color_by else "")


def _color_by(args: argparse.Namespace, quantities: QuantityTable) -> str | None:
    """``--color-by`` in its canonical spelling, or ``None``."""
    if args.color_by is None or args.color_by.lower() == "none":
        return None
    return quantities.canonical(args.color_by)


def _frame(ids: Sequence[str], columns: Sequence[Quantity | None]) -> pd.DataFrame:
    """The points plotted: one row per spectrum."""
    out: dict = {"spectrum_id": list(ids)}
    for q in columns:
        if q is None or q.name == "time" or q.name in out:
            continue
        out[q.name] = q.values
        if q.errors is not None:
            out[f"{q.name}.err"] = q.errors
    return pd.DataFrame(out)


def _make_figure(show: bool):
    """What makes the figures: ``Figure``, or ``pyplot.figure`` for a window."""
    if show:
        import matplotlib.pyplot as plt
        return plt.figure
    from matplotlib.figure import Figure
    return Figure


def _save(fig, path: Path) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    with style_context():
        fig.savefig(path)
    return path


# =============================================================================
# The plots
# =============================================================================

def list_names(series: _Series) -> list[str]:
    """``plumeIR plot list``: one line per quantity."""
    rows = []
    for q in series.quantities.catalogue(series.ids):
        v = q.values[np.isfinite(q.values)]
        held = "  held" if v.size > 1 and np.ptp(v) == 0 else ""
        rows.append((q.name, plain(q.unit), v.min(), np.median(v), v.max(), len(v), held))
    width = max([len(r[0]) for r in rows] + [4])
    lines = [f"{'name':<{width}}  {'unit':<13}{'minimum':>11}{'median':>11}{'maximum':>11}"
             f"{'spectra':>9}"]
    lines += [f"{n:<{width}}  {u:<13}{lo:>11.4g}{m:>11.4g}{hi:>11.4g}{k:>9}{held}"
              for n, u, lo, m, hi, k, held in rows]
    words = ["time", "plume"]
    try:
        words.append(f"tracer (= {series.quantities.canonical('tracer')})")
    except QuantityError:
        pass
    lines += ["", f"also: {', '.join(words)}; any name above with .err for its 1 sigma error, "
                  f"where it has one"]
    return lines


def plot_ratios(series: _Series, args: argparse.Namespace, out_dir: Path) -> list[Path]:
    """``plumeIR plot ratio``: one scatter per pair."""
    pairs = []
    for text in args.pairs:
        y, x = split_pair(text)
        pairs.append([series.quantities.resolve(n, series.ids) for n in (x, y)])

    color_by = _color_by(args, series.quantities)
    colors, color_q = series.colors(color_by, args.color_range)
    options = PlotOptions(color_by, args.color_range, args.errors,
                          args.regression)
    written: list[Path] = []
    for raw_x, raw_y in pairs:
        x, y = same_units(raw_x, raw_y)
        fit = fit_line(x, y, options.regression, series.correlation(x, y))
        notes = [series.selection.describe()] if series.selection.notes else []
        if fit is not None:
            print(plain(describe_fit(x, y, fit)))
        ax = None
        if args.show:
            with style_context():
                ax = _make_figure(True)(figsize=PANEL_SIZE, layout="constrained").add_subplot()
        fig, _ = plot_scatter(
            x, y, ax, fit=fit, colors=colors, errors=options.errors is not False,
            color=PLOT_COLORS.get(y.species) if color_by == "species" else None,
            note="; ".join(notes))
        path = out_dir / _stem("scatter", y.name, x.name, color_by=color_by)
        written.append(_save(fig, path.with_name(f"{path.name}.{args.format}")))
        if args.csv:
            csv = path.with_name(f"{path.name}.csv")
            _frame(series.ids, [x, y, color_q]).to_csv(csv, index=False)
            written.append(csv)
    return written


def plot_series(series: _Series, args: argparse.Namespace, out_dir: Path) -> list[Path]:
    """``plumeIR plot series``: stacked panels against time."""
    color_by = _color_by(args, series.quantities)
    if color_by == SPECIES:
        color_by = None            # as they are
    colors, color_q = series.colors(color_by, args.color_range)
    options = PlotOptions(color_by, args.color_range, args.errors, overlay=args.overlay,
                          join=args.join,
                          utc=args.utc)
    names = args.names or series_plots.default_series(series.quantities, series.ids)
    note = series.selection.describe() if series.selection.notes else ""
    fig, _ = series_plots.plot_series(series.quantities, names, ids=series.all_ids,
                                      fig=_make_figure(True)() if args.show else None,
                                      keep=series.selection.keep, colors=colors,
                                      errors=options.errors is not False,
                                      overlay=options.overlay, utc=options.utc,
                                      join=options.join,
                                      acquired=getattr(series.stored, "acquired", None), note=note)
    shown = args.names if len(args.names) <= 4 else [*args.names[:3], "etc"]
    path = out_dir / _stem("series", *shown, *(["overlay"] if args.overlay else []),
                           *([] if args.join else ["points"]),
                           color_by=color_by)
    written = [_save(fig, path.with_name(f"{path.name}.{args.format}"))]
    if args.csv:
        columns = [q for p in series_plots.series_panels(series.quantities, series.ids, names) for q in p]
        csv = path.with_name(f"{path.name}.csv")
        _frame(series.ids, [*columns, color_q]).to_csv(csv, index=False)
        written.append(csv)
    return written


def plot_fits(results_dir: Path, args: argparse.Namespace, out_dir: Path) -> list[Path]:
    """``plumeIR plot fit``: one spectrum's fit per window."""
    from plumeIR.plotting.figure_sets import fit_figures, save_figures
    from plumeIR.plotting.fit import window_titles
    from plumeIR.selection import find_spectrum
    from plumeIR.series.results import load_results

    results = load_results(results_dir)
    ids = results.spectrum_ids
    k = find_spectrum(ids, args.spectrum)
    fits = results.fits(k)
    unknown = [w for w in args.windows if w not in fits]
    if unknown:
        raise PlumeIRError(f"no window {', '.join(unknown)} in this series; it has "
                           f"{', '.join(fits)}")
    if args.windows:
        fits = {w: fits[w] for w in args.windows}
    print(f"spectrum {k + 1} of {len(ids)}: {ids[k]}")
    figures = fit_figures(fits, geometry=results.geometry, spec_type=results.spec_type(k),
                          titles=window_titles(results.window_configs),
                          heading=f"Spectrum {k + 1} of {len(ids)}: {ids[k]}",
                          names=f"fit_{{window}}_{{spectrum}}.{args.format}",
                          figure=_make_figure(True) if args.show else None)
    return save_figures(figures, out_dir)


def plot_canvas(results_dir: Path, args: argparse.Namespace, out_dir: Path) -> list[Path]:
    """``plumeIR plot canvas``: the final figures of ``--save-plots``."""
    from plumeIR.layouts.canvas import final_figures
    from plumeIR.plotting.figure_sets import save_figures
    from plumeIR.plotting.fit import window_titles
    from plumeIR.layouts.inspector import InspectOptions
    from plumeIR.layouts.view_state import ViewState
    from plumeIR.series.results import load_results

    if args.regression == "none":
        raise PlumeIRError("--regression none: the canvas' ratios always have a line")
    results = load_results(results_dir)
    view = InspectOptions(color_by=args.color_by, regression=args.regression,
                          where=tuple(args.where), start=args.start, stop=args.stop
                          ).apply(results, ViewState.for_finished(results))
    if results.n_received:
        # The last one, as a run's.
        view = view.select(results, results.n_received - 1 if view.kept is None
                           else int(np.flatnonzero(view.kept)[-1])).deselect()
    return save_figures(final_figures(results, view, window_titles(results.window_configs),
                                      label=results.quantities.geometry or ""), out_dir)


def main(argv: list[str] | None = None) -> int:
    """
    Entry point of ``plumeIR plot``.

    Returns
    -------
    int
        Exit status: 0, or 1 when the folder or a name cannot be used.
    """
    args = build_parser().parse_args(argv)
    logging.basicConfig(level=logging.WARNING, format="%(levelname)-7s %(message)s")
    results_dir = args.results_dir.expanduser()
    try:
        if args.what in ("canvas", "fit"):
            out_dir = (args.output_dir or results_dir / PLOTS_DIR).expanduser()
            draw = plot_canvas if args.what == "canvas" else plot_fits
            written = draw(results_dir, args, out_dir)
        else:
            series = _Series(read_results_folder(results_dir, require_fits=False), args)
            if args.what == "list":
                print("\n".join(list_names(series)))
                return 0
            out_dir = (args.output_dir or results_dir / PLOTS_DIR).expanduser()
            print(series.selection.describe())
            draw = plot_ratios if args.what == "ratio" else plot_series
            written = draw(series, args, out_dir)
    except (PlumeIRError, OSError) as exc:
        logger.error("%s", exc)
        return 1
    for path in written:
        print(path)
    if getattr(args, "show", False):
        import matplotlib.pyplot as plt
        plt.show()
        plt.close("all")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
