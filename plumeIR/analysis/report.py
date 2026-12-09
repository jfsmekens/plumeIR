"""
The composition analysis of finished series, as tables and a text summary
(the command line is :mod:`plumeIR.analysis.cli`).

:func:`analyse_series` reads results folders and computes, per series: the York line
and the pooled ratio of every gas against the reference, the spread of the
moving-window slopes, the all-gas (rank-1) composition with its molar
fractions, the moving all-gas composition, and the rank table.
:func:`write_analysis` writes them as CSV with ``analysis.txt``.  Nothing is
refitted; no figure is drawn here (``plumeIR.plotting.analysis_report``).

Settings and their defaults (decided 2026-11-16):
windows of 2 minutes, centred (a finished series), offsets per window (a
background that drifts slowly with the plume level; the pooled ratio is
the one to quote), the reference SO2 when present.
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
    moving_ratio, pooled_ratio, quoted_error, series_ratios, window_spread,
)
from plumeIR.config.objects import SolarGeometry
from plumeIR.exceptions import PlumeIRError
from plumeIR.quantities import SOLAR_TRACER, QuantityTable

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
        Window width in ``unit``, for the pooled ratio, the moving windows
        and the all-gas fit's offsets.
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
    jackknife : bool
        Jackknife errors of the all-gas fits (the moving ones cost most).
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
    jackknife:  bool = True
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
        g g⁻¹; gases molar; ``unit``): ``series_line``,
        ``series_line_err`` (block jackknife over windows of ``width``, York's
        where it cannot be computed), ``series_line_err_york``,
        ``series_line_mswd``, ``pooled``, ``pooled_err`` (the same),
        ``pooled_err_york``, ``pooled_mswd``, ``window_median``, ``window_p05``, ``window_p95``,
        ``all_gas``, ``all_gas_err``; and one row per species (reference
        included) of ``fraction``, ``fraction_err`` (molar, over the gases;
        NaN for aerosols), ``mass_fraction``, ``mass_fraction_err`` (over
        every species).
    composition : Composition
    moving : MovingComposition
    rank : pandas.DataFrame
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
    rank:        pd.DataFrame = field(repr=False)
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
    c = composition(comp, gases, reference=reference, intercept="window", width=w, unit=unit,
                    jackknife=settings.jackknife)
    mc = moving_composition(comp, w, gases, reference=reference, unit=unit,
                            jackknife_blocks=8 if settings.jackknife else 0)
    rank = rank_table(comp, gases, intercept="window", width=w, unit=unit)
    rows = {}
    for g in gases:
        row = dict(unit=c.ratios.loc[g, "unit"], fraction=c.ratios.loc[g, "fraction"],
                   fraction_err=c.ratios.loc[g, "fraction_err"],
                   mass_fraction=c.ratios.loc[g, "mass_fraction"],
                   mass_fraction_err=c.ratios.loc[g, "mass_fraction_err"])
        if g != reference:
            rt = series_ratios(comp, g, reference, jackknife_width=w, unit=unit)
            pt = pooled_ratio(comp, g, reference, w, unit=unit)
            rr, pr = rt.iloc[0], pt.iloc[0]
            sp = window_spread(moving_ratio(comp, g, reference, w, unit=unit)).iloc[0]
            row.update(series_line=rr.slope, series_line_err=quoted_error(rt)[0],
                       series_line_err_york=rr.slope_err, series_line_mswd=rr.mswd,
                       pooled=pr.slope, pooled_err=quoted_error(pt)[0],
                       pooled_err_york=pr.slope_err, pooled_mswd=pr.mswd,
                       window_median=sp["median"], window_p05=sp["lower"],
                       window_p95=sp["upper"], all_gas=c.ratios.loc[g, "ratio"],
                       all_gas_err=c.ratios.loc[g, "ratio_err"])
        rows[g] = row
    ratios = pd.DataFrame.from_dict(rows, orient="index")
    ratios.index.name = "gas"
    return SeriesAnalysis(label=label, results_dir=Path(results_dir), comp=comp, reference=reference,
                       ratios=ratios, composition=c, moving=mc, rank=rank)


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
        ``full_sun_line_err``, ``full_sun_pooled`` and
        ``full_sun_pooled_err``; NaN where too few spectra are left.
    """
    sunny = replace(a.comp, valid=a.comp.valid & mask[:, None])
    out = a.ratios.copy()
    for g in out.index:
        if g == a.reference:
            continue
        line = series_ratios(sunny, g, a.reference, jackknife_width=settings.width,
                             unit=settings.unit)
        pooled = pooled_ratio(sunny, g, a.reference, settings.width, unit=settings.unit)
        out.loc[g, "full_sun_n"] = int(line.iloc[0]["n"])
        out.loc[g, "full_sun_line"] = line.iloc[0]["slope"]
        out.loc[g, "full_sun_line_err"] = quoted_error(line)[0]
        out.loc[g, "full_sun_pooled"] = pooled.iloc[0]["slope"]
        out.loc[g, "full_sun_pooled_err"] = quoted_error(pooled)[0]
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
    from plumeIR.output import load_results

    settings = settings or AnalysisSettings()
    names = [Path(d).expanduser().resolve().name for d in results_dirs]
    if len(set(names)) != len(names):
        raise PlumeIRError(f"results folders must have distinct names, got {names}")
    out = []
    for d in results_dirs:
        stored = load_results(d, require_fits=False)
        label = stored.results_dir.name
        fits = getattr(stored, "fits", None)
        if fits is None:
            logger.info("%s: no stored fits (a results folder written before 2026-11-12): "
                        "errors treated as independent", label)
        comp = composition_table(stored.table, stored.config, series=label, min_r2=settings.min_r2,
                                 fits=fits)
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
        quantities = QuantityTable.from_results(stored)
        if xt is not None:           # this analysis's ΔX, not one on disk
            quantities.add_xgas(xt.to_frame())
        a = replace(a, color_by=getattr(plot, "color_by", None), quantities=quantities)
        mask = full_sun_mask(observations, comp.spectrum_id, settings.min_visible)
        if mask is not None:
            a = replace(a, ratios=_with_full_sun(a, mask, settings))
        out.append(a)
    return sorted(out, key=lambda a: a.comp.time.min())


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
    rank = pd.concat({a.label: a.rank for a in analyses}, names=["series"])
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


def analysis_summary(analyses: list[SeriesAnalysis], settings: AnalysisSettings,
                     versions: dict | None = None) -> str:
    """The text of ``analysis.txt``."""
    w = f"{settings.width:g} {'min' if settings.unit == 'minutes' else 'spectra'}"
    lines = ["plumeIR composition analysis", "",
             f"windows         {w}, centred; offsets per window (a background "
             f"constant within each)",
             "quote           the pooled ratio (one slope, an intercept per window); the "
             "series line is biased",
             "                high where the background drifts with the plume level "
             "(docs/USAGE.md, Composition analysis)",
             f"errors          block jackknife, one block per {w} window (York's, "
             "√MSWD-scaled, are",
             "                in ratios.csv: 1.4-1.9x smaller on the validation series, "
             "missing slow variation)"]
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
        lines += ["", f"ratio to {a.reference:<6}  series line         pooled              "
                  f"all species         window 5-95%       unit"]
        for g, r in a.ratios.drop(index=a.reference).iterrows():
            spread = f"{r.window_p05:.4g} - {r.window_p95:.4g}"
            lines.append(f"  {g:<14}{_pm(r.series_line, r.series_line_err):<20}"
                         f"{_pm(r.pooled, r.pooled_err):<20}{_pm(r.all_gas, r.all_gas_err):<20}"
                         f"{spread:<20}{r.unit}")
        if "full_sun_n" in a.ratios:
            lines += ["", f"full sun        the same from spectra with a sun fraction ≥ "
                      f"{settings.min_visible:g} only: a ratio that moves by more",
                      "                than its error follows the sun, not the plume",
                      f"ratio to {a.reference:<6}  n     series line         pooled"]
            for g, r in a.ratios.drop(index=a.reference).iterrows():
                lines.append(f"  {g:<14}{int(r.full_sun_n):<6}"
                             f"{_pm(r.full_sun_line, r.full_sun_line_err):<20}"
                             f"{_pm(r.full_sun_pooled, r.full_sun_pooled_err)}")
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
        rk = a.rank.dropna(subset=["delta_chi2"])
        excess = rk.delta_chi2 / rk.delta_dof
        lines += ["", "components      χ² removed / expected from noise: "
                  + ", ".join(f"rank {k} {v:.3g}×" for k, v in excess.items())]
        extra = [k for k, v in excess.items() if k >= 2 and v > RANK_FLAG]
        if extra:
            lines.append(f"                more than one source, or errors that understate "
                         f"the scatter: rank {max(extra)} still removes "
                         f"{excess[max(extra)]:.3g}× noise; the single-source composition "
                         f"mixes them")
    return "\n".join(lines) + "\n"
