"""
The straight line through a gas ratio's points, as the ratio panels draw it.

Siegel repeated medians, Theil-Sen, or orthogonal distance regression (York
et al. 2004).  The choices and their basis: ``plotting/state.py``.
"""

from __future__ import annotations

import logging
from dataclasses import dataclass

import numpy as np
from scipy.stats import siegelslopes, theilslopes

from plumeIR.config.objects import RATIO_REGRESSIONS
from plumeIR.regression import RegressionError, york_fit

logger = logging.getLogger(__name__)

#: 95% two-sided normal quantile: converts Theil-Sen's 95% slope interval to 1σ.
_Z95 = 1.959963984540054


#: Command-line names of the regressions, and the configs' names for them.
REGRESSIONS: dict[str, str] = {"york": "odr", "odr": "odr", "siegel": "siegel",
                               "theil": "theil"}


@dataclass(frozen=True)
class RatioFit:
    """
    A straight line ``y = slope·x + intercept`` through one ratio's points.

    Attributes
    ----------
    slope : float
        The ratio y/x (molar, or mass when an aerosol is involved).
    intercept : float
        Column of y at zero x: the background.
    slope_err : float
        1σ of the slope: for ODR the York error, scaled by ``sqrt(mswd)``
        when ``mswd > 1`` or the fit is unweighted
        (:class:`plumeIR.regression.LineFit`); Theil-Sen's 95% interval /
        3.92; NaN for Siegel, which gives none.
    intercept_err : float
        1σ of the intercept (ODR only; NaN otherwise).
    n : int
        Points used.
    method : str
        One of ``RATIO_REGRESSIONS``.
    mswd : float
        ODR only: reduced chi-square of the weighted residuals, expected 1
        when the column errors explain the scatter (NaN otherwise, and for
        an unweighted ODR, where it has no absolute meaning).
    """
    slope:         float
    intercept:     float
    slope_err:     float
    intercept_err: float
    n:             int
    method:        str
    mswd:          float = float("nan")


def fit_ratio(
    x: np.ndarray,
    y: np.ndarray,
    sx: np.ndarray | None = None,
    sy: np.ndarray | None = None,
    method: str = "siegel",
    r: np.ndarray | float = 0.0,
) -> RatioFit | None:
    """
    Regress ``y`` on ``x`` with a free intercept.

    Parameters
    ----------
    x, y : np.ndarray
        Columns, shape ``(n,)``.  Non-finite pairs are dropped.
    sx, sy : np.ndarray or None
        1σ errors of ``x`` and ``y``.  Used by ODR only, and only when every
        retained error is finite and positive; otherwise ODR is unweighted.
    method : str
        ``'siegel'``, ``'theil'`` or ``'odr'``.
    r : np.ndarray or float
        Correlation of the errors of ``x`` and ``y`` (per point, or one
        value), for weighted ODR; 0 for species fitted in different windows.

    Returns
    -------
    RatioFit or None
        ``None`` with fewer than three usable points, or when ``x`` does not
        vary.

    Raises
    ------
    ValueError
        For an unknown method.
    """
    if method not in RATIO_REGRESSIONS:
        raise ValueError(f"Unknown ratio regression {method!r}; "
                         f"expected one of {RATIO_REGRESSIONS}")
    x, y = np.asarray(x, dtype=float), np.asarray(y, dtype=float)
    ok = np.isfinite(x) & np.isfinite(y)
    if ok.sum() < 3 or np.ptp(x[ok]) == 0:
        return None
    xo, yo = x[ok], y[ok]
    nan = float("nan")

    if method == "siegel":
        res = siegelslopes(yo, xo)
        return RatioFit(float(res.slope), float(res.intercept), nan, nan,
                        int(ok.sum()), method)

    if method == "theil":
        res = theilslopes(yo, xo)
        err = (res.high_slope - res.low_slope) / (2 * _Z95)
        return RatioFit(float(res.slope), float(res.intercept), float(err), nan,
                        int(ok.sum()), method)

    # ODR: York et al. (2004), weighted when every retained error is usable.
    sxo = None if sx is None else np.asarray(sx, dtype=float)[ok]
    syo = None if sy is None else np.asarray(sy, dtype=float)[ok]
    ro = np.nan_to_num(np.broadcast_to(np.asarray(r, dtype=float), ok.shape)[ok], nan=0.0)
    weighted = (sxo is not None and syo is not None
                and np.all(np.isfinite(sxo)) and np.all(sxo > 0)
                and np.all(np.isfinite(syo)) and np.all(syo > 0))
    try:
        line = york_fit(xo, yo, sxo, syo, ro) if weighted else york_fit(xo, yo)
    except RegressionError as exc:
        logger.warning("ODR ratio fit failed: %s", exc)
        return None
    return RatioFit(line.slope, line.intercept, line.slope_err,
                    line.intercept_err, line.n, method,
                    line.mswd if weighted else nan)


# =============================================================================
# Series state
# =============================================================================

#: Error correlations are clipped to ±this (York needs |ρ| < 1).
MAX_CORRELATION = 0.999


def fit_correlation(fit, a: str, b: str) -> float:
    """
    Correlation of the errors of parameters ``a`` and ``b`` in one fit, from
    its covariance; NaN when it has none or did not vary both.

    Parameters
    ----------
    fit : FitResult
    a, b : str
    """
    names = list(fit.varied_names)
    c = fit.covariance
    if c is None or a not in names or b not in names:
        return np.nan
    i, j = names.index(a), names.index(b)
    v = c[i, i] * c[j, j]
    return float(c[i, j] / np.sqrt(v)) if np.isfinite(v) and v > 0 else np.nan
