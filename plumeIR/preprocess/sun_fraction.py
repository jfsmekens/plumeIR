"""
How much of the sun each solar-occultation spectrum saw.

Per spectrum and spectral range (:data:`plumeIR.ephemeris.VISIBLE_RANGES`:
MIR 1750-3000 cm⁻¹, NIR ≥ 4000 cm⁻¹; only those the fit windows use):

- the **sun level**, the 98th percentile of the single beam over the range.
  It reads the clean continuum: saturated and plume-absorbed lines pull a
  median down (1.5% per 10¹⁸ molec cm⁻² of SO2 in the SO2 window);
- the **full-sun level**, the 95th percentile of the sun levels of the whole
  series (``full_sun : series``) or of the spectra in the last
  ``full_sun_window`` minutes (``trailing``, which needs no later spectrum);
- the **sun fraction**, their ratio clipped to [0, 1].

A spectrum below ``min_sun_fraction`` in any range the windows use is skipped
(``series``), or only flagged (``trailing``, whose early full-sun levels rest
on a few spectra: a spectrum dropped against one could not be fitted later).
On 2021-08-12 set 2 R² is flat above 0.2 and collapses below, hence the
default.  Cloud also lowers the level without cutting the disk, so the
fraction overestimates how far off the pointing was.
"""

from __future__ import annotations

from collections.abc import Sequence
from dataclasses import dataclass, field

import numpy as np
import pandas as pd

from plumeIR.config.objects import FitWindowConfig
from plumeIR.ephemeris import VISIBLE_RANGES, visible_range
from plumeIR.exceptions import PlumeIRError
from plumeIR.spectra.spectrum import Spectrum

#: Percentile of the sun levels of many spectra taken as the full-sun level.
FULL_SUN_PERCENTILE = 95.0

#: Percentile of a spectrum's single beam over a range taken as its sun
#: level: the bright continuum between lines.
LEVEL_PERCENTILE = 98.0

#: Least extent of a range a spectrum must cover for its level there [cm⁻¹].
MIN_RANGE_COVERAGE = 250.0

#: Below this fraction a spectrum is marked ``sun_partial``: every column and
#: Xgas reads low, by a common factor, for a reason not known.
FULL_SUN_FRACTION = 0.9


@dataclass(frozen=True)
class SunFractions:
    """
    The sun-fraction measurements of a series.

    Every array has shape ``(n_spectra,)``.

    Attributes
    ----------
    level, full_level, fraction : dict of np.ndarray
        Per range the windows use.  NaN where a spectrum does not cover the
        range.
    provisional : np.ndarray of bool
        Trailing mode: the full-sun level rests on the first
        ``full_sun_warmup`` spectra.
    below_min : np.ndarray of bool
        Below ``min_sun_fraction`` in some range used (a NaN fraction is not).
    partial : np.ndarray of bool
        Below :data:`FULL_SUN_FRACTION` in some range used.
    mode : str
        ``'series'`` or ``'trailing'``.
    min_fraction, window_min : float
        ``min_sun_fraction`` and ``full_sun_window`` [min].
    """
    level:        dict = field(repr=False)
    full_level:   dict = field(repr=False)
    fraction:     dict = field(repr=False)
    provisional:  np.ndarray = field(repr=False)
    below_min:    np.ndarray = field(repr=False)
    partial:      np.ndarray = field(repr=False)
    mode:         str
    min_fraction: float
    window_min:   float

    @property
    def ranges(self) -> list[str]:
        """The ranges measured, sorted."""
        return sorted(self.fraction)

    @property
    def skip(self) -> np.ndarray:
        """Spectra not to fit: those below the minimum, in ``series`` mode."""
        return self.below_min if self.mode == "series" else np.zeros_like(self.below_min)

    def best(self) -> np.ndarray:
        """One fraction per spectrum: the MIR one where there is one (a cut
        of the disk is geometric, so grey), else the NIR one."""
        nan = np.full(self.below_min.shape, np.nan)
        mir = self.fraction.get("mir", nan)
        return np.where(np.isfinite(mir), mir, self.fraction.get("nir", nan))

    def table(self, spectrum_ids: Sequence[str]) -> pd.DataFrame:
        """The columns of ``preprocess.csv``, one row per spectrum loaded."""
        out = pd.DataFrame({"spectrum_id": list(spectrum_ids)})
        for r in self.ranges:
            out[f"sun_level_{r}"] = self.level[r]
            out[f"full_sun_level_{r}"] = self.full_level[r]
            out[f"sun_fraction_{r}"] = self.fraction[r]
        out["sun_partial"] = self.partial
        out["sun_below_min"] = self.below_min
        out["sun_provisional"] = self.provisional
        return out

    def summary_lines(self) -> list[str]:
        """Lines for ``summary.txt``."""
        n = self.below_min.size
        how = ("95th percentile of the series" if self.mode == "series" else
               f"95th percentile of the last {self.window_min:g} min")
        lines = [f"sun fraction    full sun: {how}"]
        for r in self.ranges:
            f = self.fraction[r][np.isfinite(self.fraction[r])]
            if f.size:
                q = np.percentile(f, [5, 50, 95])
                lines.append(f"                {r.upper()} median {q[1]:.3f} "
                             f"[{q[0]:.3f}, {q[2]:.3f}]")
        action = "skipped" if self.mode == "series" else "flagged, fitted"
        lines.append(f"                {int(self.below_min.sum())} of {n} below "
                     f"min_sun_fraction {self.min_fraction:g} ({action})")
        partial = int((self.partial & ~self.skip).sum())
        kept = int((~self.skip).sum())
        lines.append(f"                {partial} of the other {kept} with part of the sun out of "
                     f"view (fraction < {FULL_SUN_FRACTION:g}, sun_partial):")
        lines.append("                their columns and Xgas read low; quote absolute values "
                     "from the rest")
        return lines


def sun_levels(spectra: Sequence[Spectrum], band: tuple[float, float]) -> np.ndarray:
    """
    Sun level of each spectrum over a range: the 98th percentile of the single
    beam (:data:`LEVEL_PERCENTILE`).

    Parameters
    ----------
    spectra : sequence of Spectrum
    band : tuple of float
        ``(start, stop)`` [cm⁻¹]; ``stop`` may be ``inf``.

    Returns
    -------
    np.ndarray
        Shape ``(n_spectra,)``; NaN where the spectrum covers less than
        :data:`MIN_RANGE_COVERAGE` of the range.
    """
    lo, hi = band
    levels = np.full(len(spectra), np.nan)
    for i, s in enumerate(spectra):
        inside = (s.wn >= lo) & (s.wn < hi)
        if inside.any() and np.ptp(s.wn[inside]) >= MIN_RANGE_COVERAGE:
            levels[i] = float(np.nanpercentile(s.y[inside], LEVEL_PERCENTILE))
    return levels


def _percentile(levels: np.ndarray) -> float:
    return (float(np.nanpercentile(levels, FULL_SUN_PERCENTILE))
            if np.isfinite(levels).any() else np.nan)


def full_sun_series(levels: np.ndarray) -> np.ndarray:
    """The full-sun level over the whole series, repeated per spectrum."""
    return np.full(levels.shape, _percentile(levels))


def full_sun_trailing(levels: np.ndarray, seconds: np.ndarray, window_min: float) -> np.ndarray:
    """
    The full-sun level of each spectrum from those in the minutes up to it.

    Parameters
    ----------
    levels : np.ndarray
        Sun level per spectrum.
    seconds : np.ndarray
        Acquisition time of each [s], any origin, any order.
    window_min : float
        Window length [min].

    Returns
    -------
    np.ndarray
        The 95th percentile of the levels in ``[t − window, t]``.
    """
    return np.array([_percentile(levels[(seconds <= t) & (seconds >= t - 60.0 * window_min)])
                     for t in seconds])


def sun_fraction(levels: np.ndarray, full: np.ndarray) -> np.ndarray:
    """``levels / full`` clipped to [0, 1]; NaN without a positive full-sun level."""
    out = np.full(levels.shape, np.nan)
    ok = np.isfinite(full) & (full > 0)
    out[ok] = np.clip(levels[ok] / full[ok], 0.0, 1.0)
    return out


def measure_sun_fraction(
    spectra: Sequence[Spectrum],
    windows: Sequence[FitWindowConfig],
    min_sun_fraction: float = 0.0,
    full_sun: str = "series",
    full_sun_window: float = 60.0,
    full_sun_warmup: int = 10,
) -> SunFractions:
    """
    Measure the sun fraction of every spectrum of a series.

    Parameters
    ----------
    spectra : sequence of Spectrum
    windows : sequence of FitWindowConfig
        Their centres choose the ranges measured
        (:func:`plumeIR.ephemeris.visible_range`).
    min_sun_fraction, full_sun, full_sun_window, full_sun_warmup
        The ``*PREPROCESS`` keys.

    Returns
    -------
    SunFractions

    Raises
    ------
    PlumeIRError
        In ``trailing`` mode, if a spectrum has no acquisition time.
    """
    n = len(spectra)
    provisional = np.zeros(n, dtype=bool)
    seconds = None
    if full_sun == "trailing":
        times = [s.time_utc if s.time_utc is not None else s.timestamp for s in spectra]
        if any(t is None for t in times) or len({t.tzinfo is None for t in times}) > 1:
            raise PlumeIRError("PREPROCESS.full_sun : trailing needs the acquisition time of "
                               "every spectrum, in one time scale")
        seconds = np.array([t.timestamp() for t in times])
        # Rank within the window: how many spectra the level rests on.
        counts = np.array([np.sum((seconds <= t) & (seconds >= t - 60.0 * full_sun_window))
                           for t in seconds])
        provisional = counts <= full_sun_warmup

    level, full_level, fraction = {}, {}, {}
    for r in sorted({visible_range(0.5 * (w.wn_start + w.wn_stop)) for w in windows}):
        level[r] = sun_levels(spectra, VISIBLE_RANGES[r])
        full_level[r] = (full_sun_series(level[r]) if seconds is None else
                         full_sun_trailing(level[r], seconds, full_sun_window))
        fraction[r] = sun_fraction(level[r], full_level[r])

    def any_below(limit: float) -> np.ndarray:      # NaN compares False
        return np.any([f < limit for f in fraction.values()] or [np.zeros(n, bool)], axis=0)

    return SunFractions(level=level, full_level=full_level, fraction=fraction,
                        provisional=provisional, below_min=any_below(min_sun_fraction),
                        partial=any_below(FULL_SUN_FRACTION), mode=full_sun,
                        min_fraction=float(min_sun_fraction), window_min=float(full_sun_window))
