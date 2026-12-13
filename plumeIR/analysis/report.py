"""
The composition analysis of finished series, as tables and a text summary
(the command line is :mod:`plumeIR.cli.analyse`).

:func:`analyse_series` reads results folders and computes, per series: the
series line (one ODR line) of every gas against the reference, and whether
that ratio changes along the series (:func:`plumeIR.analysis.change.ratio_change`:
the windows' slopes against their own scatter, and their trends with time and
plume level); the all-gas (rank-1) composition with its molar fractions, the
moving all-gas composition, and the rank table.  With
``AnalysisSettings.pooled``, also the pooled ratio and the jackknife errors.
:func:`write_analysis` writes them as CSV with ``analysis.txt``.  Nothing is
refitted; no figure is drawn here (``plumeIR.plotting.analysis_report``).

Settings and their defaults (decided 2026-11-16; revised 2026-12-12,
developer): windows of 2 minutes, the reference SO2 when present.  The
ratio a series reports is its series line, with its ODR error and the
change test beside it.  The pooled ratio (an intercept per window) and the
block-jackknife errors are an option: they hold only where a drifting
background, not the plume's composition, moves the window intercepts, and
on the layer example HCl and HF, which have no ambient background, are the
ratios they move most.
"""

from __future__ import annotations

import logging
from dataclasses import dataclass, field, replace
from pathlib import Path

import numpy as np
import pandas as pd

from plumeIR.analysis.components import (
    Composition, MovingComposition, composition, moving_composition, rank_table,
)
from plumeIR.analysis.data import CompositionTable, composition_table, molecule
from plumeIR.analysis.xgas import (
    DEFAULT_DEGREE, DEFAULT_MIN_VISIBLE, DEFAULT_PLUME_SIGMA, XgasSettings, XgasTable,
    apply_xgas, full_sun_mask, read_observations, write_xgas,
    xgas_summary, xgas_table,
)
from plumeIR.analysis.ratios import (
    pooled_ratio, series_ratios,
)
from plumeIR.analysis.change import CHANGE_COLUMNS, CHANGE_P, ratio_change
from plumeIR.config.objects import SolarGeometry
from plumeIR.exceptions import PlumeIRError
from plumeIR.quantities import SOLAR_TRACER, QuantityTable
from plumeIR.series.names import ANALYSIS_DIR

logger = logging.getLogger(__name__)

RATIOS_NAME = "ratios.csv"
MOVING_NAME = "moving_composition.csv"
RANK_NAME = "rank.csv"
SUMMARY_NAME = "analysis.txt"
#: A further component removing this many times what noise would is reported.
RANK_FLAG = 5.0


@dataclass(frozen=True)
class AnalysisSettings:
    """
    Settings of a composition analysis.

    Attributes
    ----------
    width : float
        Window width in ``unit``: the windows of the change test and the
        moving windows; with ``pooled``, the offsets and jackknife blocks of
        the pooled ratio and the pooled all-gas fit.
    unit : {'minutes', 'spectra'}
    reference : str or None
        Gas the ratios are quoted against; SO2 when present, else the first.
    gases : tuple of str or None
        Gases to analyse; every target gas of the series when ``None``, but
        for a path tracer (:func:`path_tracers`).
    exclude : tuple of str
        Species left out of the analysis, from ``gases`` or the series'
        targets (e.g. WATER on the layer example, which falls as the plume
        rises; developer, 2026-11-19). Never inferred: a species that
        anti-correlates with the reference can still be an emission.
    min_r2 : float or None
        Spectra whose target window fitted below this R² are left out.
    pooled : bool
        Also the pooled ratio (one slope, an intercept per window), the
        all-gas fit with an offset per window, and block-jackknife errors
        of these and of the series line: an interpretation, for a background
        that drifts with the plume (developer, 2026-12-12); off by default.
        (Replaced ``jackknife``, which switched the all-gas jackknife
        errors, then the only ones; its errors are formal since.)
    correlated : bool
        Use the error correlation of species fitted in one window (from the
        stored fit covariances); ``False`` treats every error as
        independent, as before 2026-11-18, for comparison.
    min_visible, plume_sigma, background_degree
        Xgas / ΔX of solar series (:class:`plumeIR.analysis.xgas.XgasSettings`):
        least visible fraction of the sun, the out-of-plume threshold in
        units of the reference gas's fit error, the degree of the
        background in time.
    xgas_color_by : str
        Colour of the Xgas figures' points: ``gas`` (the species' colour),
        ``window``, or a quantity's name (``plumeIR.quantities``).
    ratio_color_by : str or None
        Colour of the ratio scatter's points: a quantity's name
        (``plumeIR.quantities``), ``species`` or ``none``; the run's own ``*PLOT color_by`` when ``None``.
    """
    width:      float = 2.0
    unit:       str = "minutes"
    reference:  str | None = None
    gases:      tuple | None = None
    exclude:    tuple = ()
    min_r2:     float | None = None
    pooled:     bool = False
    correlated: bool = True
    min_visible:       float = DEFAULT_MIN_VISIBLE
    plume_sigma:       float = DEFAULT_PLUME_SIGMA
    background_degree: int = DEFAULT_DEGREE
    xgas_color_by:     str = "gas"
    ratio_color_by:    str | None = None

    def xgas_settings(self, reference: str | None) -> XgasSettings:
        """The :class:`XgasSettings` of these settings."""
        return XgasSettings(reference=reference, plume_sigma=self.plume_sigma,
                            min_visible=self.min_visible, degree=self.background_degree)


@dataclass(frozen=True)
class SeriesAnalysis:
    """
    The analysis of one series.

    Attributes
    ----------
    label : str
        The results folder's name.
    results_dir : Path
    comp : CompositionTable
    reference : str
    ratios : pandas.DataFrame
        One row per species other than the reference (aerosols by mass,
        g g⁻¹; gases molar; ``unit``): ``series_line``, ``series_line_err``
        (ODR, √MSWD-scaled above 1), ``series_line_mswd``; the change test
        (:data:`plumeIR.analysis.change.CHANGE_COLUMNS`: ``windows``,
        ``window_p05``, ``window_p95``, ``chi2_dof``, ``p_windows``,
        ``rho_time``, ``p_time``, ``rho_level``, ``p_level``, ``change``);
        ``all_gas``, ``all_gas_err``; with ``pooled`` (:data:`POOLED`):
        ``series_line_err_jk``, ``pooled``, ``pooled_err_jk``,
        ``pooled_err_odr``, ``pooled_mswd``, ``pooled_windows`` (a jackknife
        error is NaN below 5 windows).  And one row per species (reference
        included) of ``fraction``, ``fraction_err`` (molar, over the gases;
        NaN for aerosols), ``mass_fraction``, ``mass_fraction_err`` (over
        every species), ``scatter`` (a gas's reduced χ² in the all-gas fit,
        :func:`~plumeIR.analysis.components.species_scatter`, 1 for a gas that
        follows the mixture within its errors; an aerosol's MSWD against the
        reference; above 1 the errors are scaled by its square root).
    composition : Composition
    moving : MovingComposition
    rank : pandas.DataFrame or None
        The source count over the gases only (:func:`rank_table`); ``None``
        with fewer than two gases.  Aerosols are left out of it (developer,
        2026-12-12): they are a by-product, condensed in the plume from plume
        and ambient H2O, so they take in water from outside the gas mixture
        and count as sources of their own (layer example: four with H2SO4_aq
        and WATER, two without); ``ratios.scatter`` says how far each
        follows the gas mixture.
    xgas : XgasTable or None
        Xgas, backgrounds and ΔX (solar series); ``None`` otherwise.  ``comp``
        then carries Xgas's mask for the ambient target gases and, where
        one exists, their background (strategy ``xgas``):
        :func:`plumeIR.analysis.xgas.apply_xgas`.
    color_by : str or None
        The run's ``*PLOT color_by``.
    quantities : QuantityTable or None
        Every per-spectrum quantity of the series, by name, as retrieved
        (``plumeIR.quantities``): what its figures can be coloured by.
    tracers : tuple of str
        Targets left out as path tracers (:func:`path_tracers`).
    """
    label:       str
    results_dir:     Path
    comp:        CompositionTable = field(repr=False)
    reference:   str
    ratios:      pd.DataFrame = field(repr=False)
    composition: Composition = field(repr=False)
    moving:      MovingComposition = field(repr=False)
    rank:        pd.DataFrame | None = field(repr=False)
    xgas:        XgasTable | None = field(default=None, repr=False)
    color_by:     str | None = None
    quantities:   QuantityTable | None = field(default=None, repr=False)
    tracers:      tuple = ()

    @property
    def gases(self) -> list[str]:
        """Every species analysed, gases and aerosols."""
        return list(self.composition.ratios.index)

    @property
    def molar_gases(self) -> list[str]:
        """The gases: what the molar fractions are of."""
        return [g for g in self.gases if g in self.comp.gases]

    @property
    def aerosols(self) -> list[str]:
        return [g for g in self.gases if g in self.comp.aerosols]


def path_tracers(config: dict, species: list[str]) -> tuple[str, ...]:
    """
    Targets that measure the light path, not the plume.

    A solar series may fit ambient N2O as a check on the path.  Its total
    column falls as the sun rises, and taken as a plume gas it ruins the
    composition (Stromboli, 2021-03-12: N2O 336%, SO2 -234%).  In the layer geometry
    a tracer cannot be a target (``*PATH``).

    Parameters
    ----------
    config : dict
        The run's typed config objects (``'geometry'``, ``'windows'``).
    species : list of str
        The series' targets.

    Returns
    -------
    tuple of str
        Solar: N2O if a target and a plume gas of no window.  Empty where
        fewer than two species would be left.
    """
    if not isinstance(config["geometry"], SolarGeometry) or SOLAR_TRACER not in species:
        return ()
    windows = config["windows"]
    windows = windows.values() if isinstance(windows, dict) else windows
    if any(SOLAR_TRACER in w.plume_gases for w in windows):
        return ()
    if len(species) < 3:
        logger.warning("%s, a path tracer, is kept in the composition: without it there are "
                       "fewer than two species", SOLAR_TRACER)
        return ()
    return (SOLAR_TRACER,)


def analyse_table(comp: CompositionTable, label: str, results_dir: Path,
                  settings: AnalysisSettings) -> SeriesAnalysis:
    """
    Analyse the composition table of one series.

    Parameters
    ----------
    comp : CompositionTable
    label : str
    results_dir : Path
    settings : AnalysisSettings

    Returns
    -------
    SeriesAnalysis

    Raises
    ------
    PlumeIRError
        For fewer than two species, no gas, or an unknown reference or
        species.
    """
    gases = list(settings.gases) if settings.gases else list(comp.species)
    missing = [g for g in gases if g not in comp.species]
    if missing:
        raise PlumeIRError(f"{label}: {missing} are not targets of the series "
                           f"(targets: {comp.species})")
    # An excluded species may be a target of some series only (a comparison of
    # several): absent here is worth a warning (a typo?), not an error.
    absent = [g for g in settings.exclude if g not in comp.species]
    if absent:
        logger.warning("%s: excluded %s not among the targets %s", label, absent,
                       comp.species)
    gases = [g for g in gases if g not in settings.exclude]
    if len(gases) < 2:
        raise PlumeIRError(f"{label}: a composition needs at least two species, got {gases}")
    molar = [g for g in gases if g in comp.gases]
    if not molar:
        raise PlumeIRError(f"{label}: no gas among {gases}: ratios and fractions need a "
                           f"reference gas")
    reference = settings.reference or ("SO2" if "SO2" in molar else molar[0])
    if reference not in molar:
        raise PlumeIRError(f"{label}: reference {reference!r} must be a gas among {molar}")
    w, unit = settings.width, settings.unit
    # One offset per series, as the series line (developer, 2026-12-12).
    c = composition(comp, gases, reference=reference, intercept="group")
    mc = moving_composition(comp, w, gases, reference=reference, unit=unit)
    molar_gases = [g for g in gases if g in comp.gases]
    rank = rank_table(comp, molar_gases, intercept="group") if len(molar_gases) >= 2 else None
    pooled = (composition(comp, gases, reference=reference, intercept="window", width=w,
                          unit=unit, jackknife=True) if settings.pooled else None)
    rows = {}
    for g in gases:
        row = dict(unit=c.ratios.loc[g, "unit"], scatter=c.ratios.loc[g, "scatter"],
                   fraction=c.ratios.loc[g, "fraction"],
                   fraction_err=c.ratios.loc[g, "fraction_err"],
                   mass_fraction=c.ratios.loc[g, "mass_fraction"],
                   mass_fraction_err=c.ratios.loc[g, "mass_fraction_err"])
        if g != reference:
            row.update(_ratio_row(comp, g, reference, settings))
            row.update(all_gas=c.ratios.loc[g, "ratio"], all_gas_err=c.ratios.loc[g, "ratio_err"])
            if pooled is not None:
                row.update(all_gas_pooled=pooled.ratios.loc[g, "ratio"],
                           all_gas_pooled_err_jk=pooled.ratios.loc[g, "ratio_err_jk"])
        rows[g] = row
    ratios = pd.DataFrame.from_dict(rows, orient="index")
    ratios.index.name = "gas"
    return SeriesAnalysis(label=label, results_dir=Path(results_dir), comp=comp, reference=reference,
                       ratios=ratios, composition=c, moving=mc, rank=rank)


#: Columns of the pooled option, in ``ratios.csv``.
POOLED: tuple[str, ...] = ("series_line_err_jk", "pooled", "pooled_err_jk", "pooled_err_odr",
                           "pooled_mswd", "pooled_windows", "all_gas_pooled",
                           "all_gas_pooled_err_jk")


def _ratio_row(comp: CompositionTable, g: str, reference: str,
               settings: AnalysisSettings) -> dict:
    """One ratio's series line, change test and, with ``settings.pooled``, pooled columns."""
    w, unit = settings.width, settings.unit
    rr = series_ratios(comp, g, reference, unit=unit,
                       jackknife_width=w if settings.pooled else None).iloc[0]
    row = dict(series_line=rr.slope, series_line_err=rr.slope_err, series_line_mswd=rr.mswd)
    row.update(ratio_change(comp, g, reference, w, unit=unit,
                            slope=rr.slope).iloc[0][list(CHANGE_COLUMNS)].to_dict())
    if settings.pooled:
        pr = pooled_ratio(comp, g, reference, w, unit=unit).iloc[0]
        row.update(series_line_err_jk=rr.slope_err_jk, pooled=pr.slope,
                   pooled_err_jk=pr.slope_err_jk, pooled_err_odr=pr.slope_err,
                   pooled_mswd=pr.mswd, pooled_windows=pr.n_windows)
    return row


def _with_full_sun(a: SeriesAnalysis, mask: np.ndarray,
                   settings: AnalysisSettings) -> pd.DataFrame:
    """
    The ratio table with the ratios of the spectra with the whole sun in view
    beside those of every spectrum (solar).

    Parameters
    ----------
    a : SeriesAnalysis
    mask : np.ndarray of bool
        The spectra kept (:func:`plumeIR.analysis.xgas.full_sun_mask`).
    settings : AnalysisSettings

    Returns
    -------
    pandas.DataFrame
        ``a.ratios`` with ``full_sun_n``, ``full_sun_line``,
        ``full_sun_line_err``, ``full_sun_change``, and with
        ``settings.pooled`` ``full_sun_pooled`` and ``full_sun_pooled_err_jk``;
        NaN where too few spectra are left.
    """
    sunny = replace(a.comp, valid=a.comp.valid & mask[:, None])
    out = a.ratios.copy()
    for g in out.index:
        if g == a.reference:
            continue
        row = _ratio_row(sunny, g, a.reference, settings)
        line = series_ratios(sunny, g, a.reference, jackknife_width=None, unit=settings.unit)
        out.loc[g, "full_sun_n"] = int(line.iloc[0]["n"])
        out.loc[g, "full_sun_line"] = row["series_line"]
        out.loc[g, "full_sun_line_err"] = row["series_line_err"]
        out.loc[g, "full_sun_change"] = row["change"]
        if settings.pooled:
            out.loc[g, "full_sun_pooled"] = row["pooled"]
            out.loc[g, "full_sun_pooled_err_jk"] = row["pooled_err_jk"]
    return out


def analyse_series(results_dirs: list[str | Path], settings: AnalysisSettings | None = None
                 ) -> list[SeriesAnalysis]:
    """
    Analyse results folders, one by one, in time order.

    Parameters
    ----------
    results_dirs : list of str or Path
    settings : AnalysisSettings or None

    Returns
    -------
    list of SeriesAnalysis
        Sorted by each series' first spectrum.

    Raises
    ------
    PlumeIRError
        For a folder that is not a results folder (``ResultsFolderError``), two
        folders with the same name, or a series that cannot be analysed.
    """
    from plumeIR.series.folder import read_quantities, read_results_folder

    settings = settings or AnalysisSettings()
    names = [Path(d).expanduser().resolve().name for d in results_dirs]
    if len(set(names)) != len(names):
        raise PlumeIRError(f"results folders must have distinct names, got {names}")
    out = []
    for d in results_dirs:
        stored = read_results_folder(d, require_fits=False)
        label = stored.results_dir.name
        fits = getattr(stored, "fits", None)
        if fits is None:
            logger.info("%s: no stored fits (a results folder written before 2026-11-12): "
                        "errors treated as independent", label)
        comp = composition_table(stored.table, stored.config, series=label, min_r2=settings.min_r2,
                                 fits=fits, acquired=getattr(stored, "acquired", None))
        if not settings.correlated and comp.correlation:
            comp = replace(comp, correlation={})
            logger.info("%s: errors treated as independent (--independent-errors)", label)
        logger.info("%s: %d spectra, gases %s", label, len(comp), comp.gases)
        ref = settings.reference if settings.reference in comp.gases else None
        observations = read_observations(stored.results_dir)
        xt = xgas_table(stored.table, comp, observations,
                        settings.xgas_settings(ref), windows=stored.config.get("windows"))
        if xt is not None:
            comp = apply_xgas(comp, xt)
        tracers = ()
        if settings.gases is None and settings.reference != SOLAR_TRACER:
            rest = [g for g in comp.species if g not in settings.exclude]
            tracers = path_tracers(stored.config, rest)
        if tracers:
            logger.info("%s: %s left out of the composition (a path tracer; name it in --gases "
                        "to include it)", label, ", ".join(tracers))
        a = replace(analyse_table(comp, label, stored.results_dir,
                                  replace(settings, exclude=(*settings.exclude, *tracers))),
                    xgas=xt, tracers=tracers)
        plot = stored.config.get("plot")
        quantities = read_quantities(stored)
        if xt is not None:           # this analysis's ΔX, not one on disk
            quantities.add_xgas(xt.to_frame())
        a = replace(a, color_by=getattr(plot, "color_by", None), quantities=quantities)
        mask = full_sun_mask(observations, comp.spectrum_id, settings.min_visible)
        if mask is not None:
            a = replace(a, ratios=_with_full_sun(a, mask, settings))
        out.append(a)
    return sorted(out, key=lambda a: a.comp.time.min())


def analyse_folder(results_dirs: str | Path | list[str | Path],
                   out_dir: str | Path | None = None,
                   settings: AnalysisSettings | None = None,
                   ) -> tuple[list[SeriesAnalysis], list[Path]]:
    """
    Analyse finished results folders and write the tables and the summary.

    What ``plumeIR analyse`` and ``plumeIR CONFIG --analyse`` write, without
    the figures (``plumeIR.plotting.figure_sets.analysis_figures``
    draws them from the analyses returned).

    Parameters
    ----------
    results_dirs : str, Path or list of them
        One or several results folders; nothing is refitted.
    out_dir : str, Path or None
        Where to write; ``RESULTS_FOLDER/analysis/`` for one folder when
        ``None``.  Required for several.
    settings : AnalysisSettings or None
        The defaults when ``None``.

    Returns
    -------
    analyses : list of SeriesAnalysis
        One per folder, in the order given.
    paths : list of Path
        The files written (:func:`write_analysis`).

    Raises
    ------
    PlumeIRError
        For a folder that is not a results folder, several folders without
        ``out_dir``, an unknown gas; ``InsufficientDataError`` for a series
        too short to analyse.
    """
    from plumeIR.provenance import package_versions

    dirs = [results_dirs] if isinstance(results_dirs, (str, Path)) else list(results_dirs)
    if out_dir is None:
        if len(dirs) != 1:
            raise PlumeIRError("several results folders need an output folder (out_dir)")
        out_dir = Path(dirs[0]).expanduser().resolve() / ANALYSIS_DIR
    settings = settings or AnalysisSettings()
    analyses = analyse_series(dirs, settings)
    paths = write_analysis(analyses, out_dir, settings, package_versions())
    return analyses, paths


def write_analysis(analyses: list[SeriesAnalysis], out_dir: str | Path,
                   settings: AnalysisSettings, versions: dict | None = None) -> list[Path]:
    """
    Write the tables and the summary of an analysis.

    Parameters
    ----------
    analyses : list of SeriesAnalysis
    out_dir : str or Path
        Created if missing.
    settings : AnalysisSettings
    versions : dict or None
        Package versions for the summary (``plumeIR.provenance``).

    Returns
    -------
    list of Path
        ``ratios.csv`` (per series and gas), ``moving_composition.csv`` (per
        spectrum), ``rank.csv`` (per series and rank), ``analysis.txt``; for a
        solar series ``xgas.csv`` (per spectrum and ambient gas: Xgas,
        background, ΔX), in ``out_dir`` for one series and ``out_dir/<series>/``
        for several.
    """
    out_dir = Path(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)
    ratios = pd.concat({a.label: a.ratios for a in analyses}, names=["series"])
    moving = pd.concat([a.moving.table.assign(spectrum_id=a.comp.spectrum_id)
                        for a in analyses], ignore_index=True)
    ranked = {a.label: a.rank for a in analyses if a.rank is not None}
    rank = (pd.concat(ranked, names=["series"]) if ranked
            else pd.DataFrame(index=pd.Index([], name="series")))
    paths = [out_dir / RATIOS_NAME, out_dir / MOVING_NAME, out_dir / RANK_NAME]
    ratios.to_csv(paths[0], float_format="%.6g")
    moving.to_csv(paths[1], index=False, float_format="%.6g")
    rank.to_csv(paths[2], float_format="%.6g")
    for a in analyses:
        if a.xgas is not None:
            sub = out_dir if len(analyses) == 1 else out_dir / a.label
            sub.mkdir(parents=True, exist_ok=True)
            paths.append(write_xgas(a.xgas, sub))
    paths.append(out_dir / SUMMARY_NAME)
    paths[-1].write_text(analysis_summary(analyses, settings, versions), encoding="utf-8")
    return paths


def _pm(v: float, e: float, digits: int = 4) -> str:
    if not np.isfinite(v):
        return "n/a"
    return f"{v:.{digits}g}" + (f" ± {e:.2g}" if np.isfinite(e) else "")


def _num(v: float, fmt: str) -> str:
    return format(v, fmt) if np.isfinite(v) else "n/a"


def _rho(rho: float, p: float) -> str:
    return f"{rho:+.2f} ({p:.2g})" if np.isfinite(rho) else "n/a"


def analysis_summary(analyses: list[SeriesAnalysis], settings: AnalysisSettings,
                     versions: dict | None = None) -> str:
    """The text of ``analysis.txt``."""
    w = f"{settings.width:g} {'min' if settings.unit == 'minutes' else 'spectra'}"
    lines = ["plumeIR composition analysis", "",
             "ratios          the series line: one ODR line through every spectrum, its "
             "error √MSWD-scaled",
             f"change          each ratio's {w} windows: their slopes against their own "
             "scatter (χ²/dof, p),",
             "                and ranked against time and plume level (Spearman ρ, p); "
             f"verdicts at p < {CHANGE_P:g}.",
             "                Where a ratio changes, the series line is an average over "
             "the series and its",
             "                error does not cover the change",
             "all gases       one fit of every gas, one offset per series; errors from its "
             "χ² curvature, each",
             "                gas's √(reduced χ²)-scaled; the source count of the gases "
             "with the same offsets;",
             "                aerosols (condensed from plume and ambient H2O) each from "
             "its own line"]
    if settings.pooled:
        lines += ["pooled          also one slope (and one all-gas fit) with an offset per "
                  f"{w} window, and",
                  "                block-jackknife errors (one block per window, none below 5): "
                  "valid where a",
                  "                drifting background, not the composition, moves the window "
                  "offsets"]
    if settings.exclude:
        lines.append(f"excluded        {', '.join(settings.exclude)}")
    if settings.min_r2 is not None:
        lines.append(f"min R²          {settings.min_r2:g}")
    if versions:
        lines.append("versions        " + ", ".join(f"{k} {v}" for k, v in versions.items()))
    for a in analyses:
        t = a.comp.time
        lines += ["", f"== {a.label}", f"folder          {a.results_dir}",
                  f"spectra         {len(a.comp)}, {t.min():%Y-%m-%d %H:%M:%S} to "
                  f"{t.max():%H:%M:%S}, {len(np.unique(a.comp.segment))} segment(s)",
                  f"gases           {', '.join(a.molar_gases)} (molar fractions are of these "
                  "only" + ("" if "H2O" in a.molar_gases else "; no H2O target: dry gases")
                  + ")"]
        if a.tracers:
            lines.append(f"left out        {', '.join(a.tracers)} (a path tracer, not plume; "
                         "--gases includes it)")
        if a.aerosols:
            desc = []
            for g in a.aerosols:
                m = molecule(g)
                desc.append(f"{g} (by mass)" if m is None else
                            f"{g} (as its {m}: molar ratio, mass fraction of the {m})")
            lines.append(f"aerosols        {'; '.join(desc)}")
        usable = {g: int(np.sum(np.isfinite(a.comp.column(g)[1]) & (a.comp.column(g)[1] > 0)))
                  for g in a.gases}
        if min(usable.values()) < len(a.comp):
            lines.append("usable          spectra with a valid value and error: "
                         + ", ".join(f"{g} {n}" for g, n in usable.items())
                         + f" of {len(a.comp)}")
        others = a.ratios.drop(index=a.reference)
        lines += ["", f"ratio to {a.reference:<6}  series line         all gases           "
                  f"windows 5-95%       unit"]
        for g, r in others.iterrows():
            spread = (f"{r.window_p05:.4g} - {r.window_p95:.4g}"
                      if np.isfinite(r.window_p05) else "n/a")
            lines.append(f"  {g:<14}{_pm(r.series_line, r.series_line_err):<20}"
                         f"{'(aerosol: its line)' if g in a.aerosols else _pm(r.all_gas, r.all_gas_err):<20}"
                         f"{spread:<20}{r.unit}")
        lines += ["", f"change          windows  χ²/dof  p        ρ time (p)      "
                  f"ρ plume (p)     reading"]
        for g, r in others.iterrows():
            lines.append(f"  {g:<14}{int(r.windows):<9}{_num(r.chi2_dof, '.3g'):<8}"
                         f"{_num(r.p_windows, '.2g'):<9}{_rho(r.rho_time, r.p_time):<16}"
                         f"{_rho(r.rho_level, r.p_level):<16}{r.change}")
        if settings.pooled:
            lines += ["", "pooled          pooled ± jackknife  ODR error  "
                      "series line ± jackknife   all gases ± jackknife"]
            for g, r in others.iterrows():
                jk = (f"± {r.pooled_err_jk:.2g}" if np.isfinite(r.pooled_err_jk)
                      else f"(no jackknife: {int(r.pooled_windows)} windows)")
                lines.append(f"  {g:<14}{_num(r.pooled, '.4g') + ' ' + jk:<20}"
                             f"{_num(r.pooled_err_odr, '.2g'):<11}"
                             f"{_pm(r.series_line, r.series_line_err_jk):<26}"
                             f"{_pm(r.all_gas_pooled, r.all_gas_pooled_err_jk)}")
        if "full_sun_n" in a.ratios:
            lines += ["", f"full sun        the same from spectra with a sun fraction ≥ "
                      f"{settings.min_visible:g} only: a ratio that moves by more",
                      "                than its error follows the sun, not the plume",
                      f"ratio to {a.reference:<6}  n     series line         reading"]
            for g, r in others.iterrows():
                lines.append(f"  {g:<14}{int(r.full_sun_n):<6}"
                             f"{_pm(r.full_sun_line, r.full_sun_line_err):<20}"
                             f"{r.full_sun_change}")
        if len(a.molar_gases) >= 2:
            lines += ["", "molar fraction (of the gases above)"]
            for g, r in a.ratios.dropna(subset=["fraction"]).sort_values(
                    "fraction", ascending=False).iterrows():
                lines.append(f"  {g:<14}{100 * r.fraction:.4g} ± {100 * r.fraction_err:.2g} %")
        if a.aerosols:
            lines += ["", "mass fraction (of every species above)"]
            for g, r in a.ratios.sort_values("mass_fraction", ascending=False).iterrows():
                lines.append(f"  {g:<14}{100 * r.mass_fraction:.4g} ± "
                             f"{100 * r.mass_fraction_err:.2g} %")
        if a.xgas is not None:
            lines += xgas_summary(a.xgas)
        if a.rank is None:
            lines += ["", "components      one gas only: no source count"]
        else:
            rk = a.rank.dropna(subset=["delta_chi2"])
            excess = rk.delta_chi2 / rk.delta_dof
            lines += ["", "components      of the gases, χ² removed / expected from noise: "
                      + ", ".join(f"rank {k} {v:.3g}×" for k, v in excess.items())]
            extra = [k for k, v in excess.items() if k >= 2 and v > RANK_FLAG]
            if extra:
                lines.append(f"                more than one source, or errors that understate "
                             f"the scatter: rank {max(extra)} still removes "
                             f"{excess[max(extra)]:.3g}× noise; the single-source composition "
                             f"mixes them")
        if a.aerosols:
            lines.append(f"aerosols        MSWD of each line to {a.reference} (1: "
                         "follows it within the errors): "
                         + ", ".join(f"{g} {a.ratios.loc[g, 'scatter']:.3g}"
                                     for g in a.aerosols))
    return "\n".join(lines) + "\n"
