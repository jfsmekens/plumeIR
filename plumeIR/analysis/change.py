"""
Whether a gas ratio changes along a series.

A series line (:func:`plumeIR.analysis.ratios.series_ratios`) is one ratio
for the whole series, and its error assumes one.  This tests that
assumption from the series' own windows: the series is cut into
consecutive, non-overlapping windows (:func:`~plumeIR.analysis.ratios.window_labels`),
an ODR line is fitted in each, and

- **the window test** compares the window slopes with the series line,
  each window weighted by its own slope error scaled by √MSWD (its own
  scatter, below 1 as well as above), so fit errors that are too small by
  the same factor everywhere do not count as change:
  ``χ² = Σ ((b_k − b) / σ_k)²`` on ``n − 1`` degrees of freedom, and its
  p-value.  Measured on 60 synthetic series of one composition with honest
  errors (10 windows): rejected at p < 0.05 in 5.0%, mean χ²/dof 0.99;
  scaling only above 1, as a quoted ODR error is, gives 3.3% and 0.85.
  The scaling stops at :data:`MSWD_FLOOR`'s quantile: a window whose points
  scatter far less than their errors (an aerosol held at zero) would
  otherwise get an error near zero and swamp the test (emission
  H2SO4_aq/SO2 χ²/dof 2e31 without it);
- **the trends** rank the window slopes against time and against the plume
  level (the window's mean reference column): Spearman's ρ and its p-value.
  Time and plume level are often confounded within a series (a plume that
  grows as it goes); both are given, never one chosen.

The verdict (:data:`VERDICTS`) reads these at :data:`CHANGE_P`.  It is a
report, not a correction: where a ratio changes, the series line is an
average over the series, and its error does not cover the change.

Decided with the developer, 2026-12-12: the series line is the ratio a
series reports, beside this test; the pooled ratio and the jackknife
errors (:func:`~plumeIR.analysis.ratios.pooled_ratio`) are an option, as an
interpretation that holds only when a drifting background, not the plume's
composition, moves the window intercepts.  Measured on the layer example
series (25 min, 2-min windows): HCl/SO2 χ²/dof 1.79 (p 0.04), HCl and HF
falling with time and plume level (5-min windows, ρ −0.90, p 0.04),
CO2/SO2 and CO/SO2 scattering without a trend; emission H2SO4_aq/SO2
χ²/dof 4.97 (p 5e-13), rising with plume level (ρ +0.60).
"""

from __future__ import annotations

import logging

import numpy as np
import pandas as pd
from scipy.stats import chi2, spearmanr

from plumeIR.analysis.data import CompositionTable
from plumeIR.analysis.ratios import (
    MIN_BLOCKS, MIN_POINTS, _error_correlation, _line, mass_ratio, window_labels,
)
from plumeIR.exceptions import PlumeIRError

logger = logging.getLogger(__name__)

#: Significance level of the window test and the trends.
CHANGE_P = 0.05
#: Fewest windows with a slope for the test (as for a jackknife error).
MIN_WINDOWS = MIN_BLOCKS
#: Lower tail probability of the smallest MSWD a window's errors are scaled
#: down to: below the 0.1% point of χ²/dof the errors are not honest, and the
#: scatter no longer measures them.
MSWD_FLOOR = 1e-3

#: The verdicts, in order of what they claim.
TOO_FEW = "too few windows to tell"
CONSTANT = "consistent with one ratio"
SCATTER = "varies, without a trend"
VERDICTS: tuple[str, ...] = (TOO_FEW, CONSTANT, SCATTER, "changes with time",
                             "changes with plume level", "changes with time and plume level")

#: Columns of :func:`ratio_change`.
CHANGE_COLUMNS: tuple[str, ...] = (
    "windows", "window_p05", "window_p95", "chi2_dof", "p_windows",
    "rho_time", "p_time", "rho_level", "p_level", "change")


def verdict(n_windows: int, p_windows: float, p_time: float, p_level: float,
            level: float = CHANGE_P) -> str:
    """
    The plain-language reading of a change test (:data:`VERDICTS`).

    A trend (with time or plume level) at ``p < level`` names what the
    ratio changes with; otherwise a window test at ``p < level`` means it
    varies without a direction; otherwise it is consistent with one ratio.

    Parameters
    ----------
    n_windows : int
        Windows with a slope; fewer than :data:`MIN_WINDOWS` cannot tell.
    p_windows, p_time, p_level : float
        p-values of the window test and the two trends (NaN: not significant).
    level : float
        Significance level.

    Returns
    -------
    str
    """
    if n_windows < MIN_WINDOWS:
        return TOO_FEW
    with np.errstate(invalid="ignore"):
        by_time, by_level = bool(p_time < level), bool(p_level < level)
    if by_time and by_level:
        return "changes with time and plume level"
    if by_time:
        return "changes with time"
    if by_level:
        return "changes with plume level"
    with np.errstate(invalid="ignore"):
        return SCATTER if bool(p_windows < level) else CONSTANT


def ratio_change(
    comp: CompositionTable,
    y: str,
    x: str,
    width: float,
    *,
    slope: float | None = None,
    unit: str = "minutes",
    by: str = "series",
    excess: bool = False,
    min_points: int = MIN_POINTS,
    r: float | None = None,
    mass: bool | None = None,
    level: float = CHANGE_P,
) -> pd.DataFrame:
    """
    Whether the ratio ``y / x`` changes along each series (or segment).

    Parameters
    ----------
    comp : CompositionTable
    y, x : str
        Gases (``y / x`` is the ratio); ``x`` sets the plume level.
    width : float
        Window width in ``unit``; consecutive windows, never crossing an
        acquisition segment.
    slope : float or None
        The series line to test against; fitted here (an ODR line over the
        series or segment) when ``None``.  Give it only with one series.
    unit : {'minutes', 'spectra'}
    by : {'series', 'segment'}
    excess, min_points, r, mass
        As for :func:`~plumeIR.analysis.ratios.moving_ratio`.
    level : float
        Significance level of the verdict.

    Returns
    -------
    pandas.DataFrame
        Indexed like :func:`~plumeIR.analysis.ratios.series_ratios`, with
        :data:`CHANGE_COLUMNS`: ``windows`` with a slope, the 5-95% range of
        their slopes, ``chi2_dof`` and ``p_windows`` (the window test),
        ``rho_time`` / ``p_time`` and ``rho_level`` / ``p_level`` (Spearman
        against the window's mean time and mean ``x``), and ``change`` (the
        verdict).  NaN statistics below :data:`MIN_WINDOWS` windows.

    Raises
    ------
    PlumeIRError
        For invalid window arguments or ``by``, or ``slope`` given with
        several groups.
    """
    if by not in ("series", "segment"):
        raise PlumeIRError(f"by must be 'series' or 'segment', got {by!r}")
    key = comp.series if by == "series" else comp.segment
    groups = pd.unique(key)
    if slope is not None and len(groups) > 1:
        raise PlumeIRError(f"slope given for {len(groups)} {by}s: give it for one only")
    mass = mass_ratio(comp, y, x) if mass is None else mass
    xv, sx = comp.column(x, excess, mass)
    yv, sy = comp.column(y, excess, mass)
    rv = _error_correlation(comp, y, x, excess, r)
    tile = window_labels(comp, width, unit=unit)
    seconds = comp.seconds()
    out = {}
    for g in groups:
        sel = key == g
        row = dict.fromkeys(CHANGE_COLUMNS, np.nan)
        b0 = slope
        if b0 is None:
            b0 = _line(xv[sel], yv[sel], sx[sel], sy[sel], rv[sel], min_points)["slope"]
        b, e, t, lev = [], [], [], []
        for k in np.unique(tile[sel]):
            w = sel & (tile == k)
            fit = _line(xv[w], yv[w], sx[w], sy[w], rv[w], min_points)
            # slope_err is √MSWD-scaled above 1 only; scale below 1 too,
            # down to the smallest MSWD honest errors give.
            dof = fit["n"] - 2
            floor = chi2.ppf(MSWD_FLOOR, dof) / dof if dof > 0 else 1.0
            err = fit["slope_err"] * np.sqrt(min(max(fit["mswd"], floor), 1.0))
            if not (np.isfinite(fit["slope"]) and np.isfinite(err) and err > 0):
                continue
            ok = w & np.isfinite(xv) & np.isfinite(yv)
            b.append(fit["slope"])
            e.append(err)
            t.append(np.nanmean(seconds[ok]))
            lev.append(np.nanmean(xv[ok]))
        b, e, t, lev = (np.asarray(v, dtype=float) for v in (b, e, t, lev))
        row["windows"] = int(b.size)
        if b.size:
            row["window_p05"], row["window_p95"] = np.percentile(b, [5, 95])
        if b.size >= MIN_WINDOWS and np.isfinite(b0):
            stat = float(np.sum(((b - b0) / e) ** 2))
            dof = b.size - 1
            row["chi2_dof"], row["p_windows"] = stat / dof, float(chi2.sf(stat, dof))
            for name, v in (("time", t), ("level", lev)):
                if np.all(np.isfinite(v)) and np.ptp(v) > 0:
                    res = spearmanr(v, b)
                    row[f"rho_{name}"], row[f"p_{name}"] = float(res.statistic), float(res.pvalue)
        row["change"] = verdict(row["windows"], row["p_windows"], row["p_time"],
                                row["p_level"], level)
        out[g] = row
    df = pd.DataFrame.from_dict(out, orient="index")
    df.index.name = by
    return df[list(CHANGE_COLUMNS)]
