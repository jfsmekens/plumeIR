"""
A series' composition analysis read one moving window at a time: what the
analysis overview (``layouts/overview.py``) shows of it.

The windows are the analysis's own (one around every spectrum,
:func:`~plumeIR.analysis.ratios.moving_ratio`), so every number equals the
one in its tables.  The window selected is the layout's
(``layouts/overview_state.py``); here every reading takes it as ``k``,
``None`` for the whole series.  Was the number half of
``plotting/analysis_state.py::AnalysisState`` (until 2026-12-12).

Imports no matplotlib.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np
import pandas as pd

from plumeIR.analysis.ratios import moving_ratio, series_ratios, window_indices
from plumeIR.analysis.report import RANK_FLAG, AnalysisSettings, SeriesAnalysis
from plumeIR.labels import pretty


@dataclass(frozen=True)
class WindowLine:
    """ODR line of one ratio over the selected window, or the whole series."""
    slope:     float
    slope_err: float
    intercept: float
    mswd:      float


class AnalysisWindows:
    """
    A series' analysis, read window by window.

    Every reading that depends on the window takes ``k``: the position of
    the spectrum whose window is read, or ``None`` for the whole series.

    Parameters
    ----------
    analysis : SeriesAnalysis
    settings : AnalysisSettings
        Those it was made with.

    Attributes
    ----------
    moving : dict
        Moving ratio to the reference, per species.
    """

    def __init__(self, analysis: SeriesAnalysis, settings: AnalysisSettings) -> None:
        self.analysis = analysis
        self.settings = settings
        self.comp = analysis.comp
        self.reference = analysis.reference
        self.species = [g for g in analysis.gases if g != self.reference]
        w, unit = settings.width, settings.unit
        self.moving = {g: moving_ratio(self.comp, g, self.reference, w, unit=unit)
                       for g in self.species}
        # The error comes from the analysis, so no jackknife here.
        self._series = {g: series_ratios(self.comp, g, self.reference, jackknife_width=None,
                                         unit=unit).iloc[0] for g in self.species}

    def __len__(self) -> int:
        return len(self.comp)

    # ------------------------------------------------------------------
    # Positions
    # ------------------------------------------------------------------

    def clip(self, k: int | None) -> int | None:
        """``k`` clipped to the spectra; ``None`` stays the whole series."""
        return None if k is None else int(np.clip(k, 0, len(self) - 1))

    def step(self, k: int | None, delta: int) -> int | None:
        """``delta`` spectra on from ``k``; from the whole series, its nearest end."""
        if k is None:
            return self.clip(0 if delta > 0 else len(self) - 1)
        return self.clip(k + delta)

    def step_window(self, k: int | None, direction: int) -> int | None:
        """One window width on from ``k`` (at least one spectrum), forward or back."""
        if k is None:
            return self.step(k, direction)
        if self.settings.unit == "spectra":
            return self.step(k, direction * max(int(round(self.settings.width)), 1))
        t = self.comp.seconds()
        to = t[k] + direction * 60.0 * self.settings.width
        if direction > 0:
            return self.clip(max(int(np.searchsorted(t, to, side="left")), k + 1))
        return self.clip(min(int(np.searchsorted(t, to, side="right")) - 1, k - 1))

    def nearest(self, time) -> int:
        """The spectrum nearest a time (or, without times, a position)."""
        if self.comp.time.isna().any():
            return int(np.clip(round(float(time)), 0, len(self) - 1))
        dt = (self.comp.time - pd.Timestamp(time)).total_seconds().to_numpy()
        return int(np.argmin(np.abs(dt)))

    # ------------------------------------------------------------------
    # Numbers
    # ------------------------------------------------------------------

    def indices(self, k: int | None) -> np.ndarray:
        """Positions of the spectra in the window around ``k``, or all."""
        if k is None:
            return np.arange(len(self))
        return window_indices(self.comp, k, self.settings.width, unit=self.settings.unit)

    @property
    def width_label(self) -> str:
        s = self.settings
        return f"{s.width:g} {'min' if s.unit == 'minutes' else 'spectra'}"

    def points(self, species: str) -> tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
        """``x, y, x error, y error`` of every spectrum, as the line fits them."""
        mr = self.moving[species]
        x, sx = self.comp.column(self.reference, mr.excess, mr.mass)
        y, sy = self.comp.column(species, mr.excess, mr.mass)
        return x, y, sx, sy

    def line(self, species: str, k: int | None = None) -> WindowLine:
        """The ODR line of the window around ``k``, or the series line (``analysis.txt``'s)."""
        row = self._series[species] if k is None else self.moving[species].table.iloc[k]
        err = (self.analysis.ratios.loc[species, "series_line_err"] if k is None
               else row["slope_err"])
        return WindowLine(*(float(v) for v in (row["slope"], err, row["intercept"],
                                               row["mswd"])))

    def pooled(self, species: str) -> tuple[float, float]:
        """
        The series' pooled ratio and its jackknife error; NaN unless the
        analysis was asked for them (``AnalysisSettings.pooled``).
        """
        r = self.analysis.ratios.loc[species]
        if "pooled" not in r:
            return float("nan"), float("nan")
        return float(r["pooled"]), float(r["pooled_err_jk"])

    @property
    def mass(self) -> bool:
        """Whether the fractions are by mass (fewer than two gases)."""
        return len(self.analysis.molar_gases) < 2

    def fractions(self, k: int) -> pd.DataFrame:
        """Fraction columns of ``Composition.ratios`` for the window around ``k``."""
        t = self.analysis.moving.table.iloc[k]
        return pd.DataFrame({out: [t[f"{g}_{col}"] for g in self.analysis.gases]
                             for out, col in (("fraction", "frac"),
                                              ("fraction_err", "frac_err"),
                                              ("mass_fraction", "mfrac"),
                                              ("mass_fraction_err", "mfrac_err"))},
                            index=self.analysis.gases, dtype=float)

    # ------------------------------------------------------------------
    # Text
    # ------------------------------------------------------------------

    def title(self, k: int | None = None) -> str:
        """The series, or the span of the window around ``k``."""
        idx, t = self.indices(k), self.comp.time
        head = f"Composition of {self.analysis.label}"
        if t.isna().any():
            span = "" if k is None else f", spectrum {k + 1}"
        else:
            fmt = "%H:%M:%S"
            span = f", {t[idx[0]]:%Y-%m-%d} {t[idx[0]].strftime(fmt)}-{t[idx[-1]].strftime(fmt)}"
        what = "whole series" if k is None else f"{self.width_label} window"
        chi2 = ("" if k is None else
                f", reduced χ² {self.analysis.moving.table['reduced_chi2'].iloc[k]:.2g}")
        return f"{head}: {what}{span} ({len(idx)} spectra{chi2})"

    def summary(self) -> list[str]:
        """The numbers to quote, one line each, as in ``analysis.txt``."""
        a = self.analysis
        lines = [f"Ratios to {pretty(self.reference)} (series line)"]
        for g in self.species:
            r = a.ratios.loc[g]
            lines += [f"   {pretty(g)}   {plus_minus(r['series_line'], r['series_line_err'])} "
                      f"{r['unit']}", f"      {r['change']}"]
        if "full_sun_line" in a.ratios:
            lines.append(f"From full-sun spectra (≥ {self.settings.min_visible:g})")
            for g in self.species:
                r = a.ratios.loc[g]
                lines += [f"   {pretty(g)}   "
                          f"{plus_minus(r['full_sun_line'], r['full_sun_line_err'])} {r['unit']}",
                          f"      {r['full_sun_change']}"]
        if "pooled" in a.ratios:
            lines.append(f"Pooled ({self.width_label} intercepts), jackknife error")
            for g in self.species:
                lines.append(f"   {pretty(g)}   {plus_minus(*self.pooled(g))}")
        if a.tracers:
            lines.append(f"Left out: {', '.join(map(pretty, a.tracers))} (path tracer)")
        if a.rank is not None:
            rank = a.rank.dropna(subset=["delta_chi2"])
            rank = rank[rank.index >= 2]
            if ((rank["delta_chi2"] / rank["delta_dof"]) > RANK_FLAG).any():
                lines.append("More than one gas source, or errors too small")
        return lines


def plus_minus(value: float, err: float) -> str:
    """``value ± err`` at four and two figures; ``not determined`` for NaN."""
    if not np.isfinite(value):
        return "not determined"
    return f"{value:.4g}" + (f" ± {err:.2g}" if np.isfinite(err) else "")
