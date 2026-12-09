"""
What the analysis viewer shows: a series' composition analysis and the window
selected in it.

No matplotlib: a GUI drives the same state with its own controls, as it does
:class:`~plumeIR.plotting.state.SeriesState`.  The windows are the analysis's
own (one around every spectrum, :func:`~plumeIR.analysis.ratios.moving_ratio`),
so every number equals the one in its tables.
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
    """York line of one ratio over the selected window, or the whole series."""
    slope:     float
    slope_err: float
    intercept: float
    mswd:      float


class AnalysisState:
    """
    A series' analysis, and the window selected.

    Parameters
    ----------
    analysis : SeriesAnalysis
    settings : AnalysisSettings
        Those it was made with.

    Attributes
    ----------
    selected : int or None
        Position of the spectrum whose window is shown; ``None`` for the whole
        series.
    moving : dict
        Moving ratio to the reference, per species.
    """

    def __init__(self, analysis: SeriesAnalysis, settings: AnalysisSettings) -> None:
        self.analysis = analysis
        self.settings = settings
        self.comp = analysis.comp
        self.reference = analysis.reference
        self.species = [g for g in analysis.gases if g != self.reference]
        self.selected: int | None = None
        w, unit = settings.width, settings.unit
        self.moving = {g: moving_ratio(self.comp, g, self.reference, w, unit=unit)
                       for g in self.species}
        # The error comes from the analysis, so no jackknife here.
        self._series = {g: series_ratios(self.comp, g, self.reference, jackknife_width=None,
                                         unit=unit).iloc[0] for g in self.species}

    def __len__(self) -> int:
        return len(self.comp)

    # ------------------------------------------------------------------
    # Selecting
    # ------------------------------------------------------------------

    def select(self, k: int | None) -> int | None:
        """Select the window around spectrum ``k`` (clipped), or the whole series."""
        self.selected = None if k is None else int(np.clip(k, 0, len(self) - 1))
        return self.selected

    def step(self, delta: int) -> int | None:
        """Move by ``delta`` spectra; from the whole series, to its nearest end."""
        if self.selected is None:
            return self.select(0 if delta > 0 else len(self) - 1)
        return self.select(self.selected + delta)

    def step_window(self, direction: int) -> int | None:
        """Move by one window width (at least one spectrum), forward or back."""
        if self.selected is None:
            return self.step(direction)
        k = self.selected
        if self.settings.unit == "spectra":
            return self.step(direction * max(int(round(self.settings.width)), 1))
        t = self.comp.seconds()
        to = t[k] + direction * 60.0 * self.settings.width
        if direction > 0:
            return self.select(max(int(np.searchsorted(t, to, side="left")), k + 1))
        return self.select(min(int(np.searchsorted(t, to, side="right")) - 1, k - 1))

    def nearest(self, time) -> int:
        """The spectrum nearest a time (or, without times, a position)."""
        if self.comp.time.isna().any():
            return int(np.clip(round(float(time)), 0, len(self) - 1))
        dt = (self.comp.time - pd.Timestamp(time)).total_seconds().to_numpy()
        return int(np.argmin(np.abs(dt)))

    # ------------------------------------------------------------------
    # Numbers
    # ------------------------------------------------------------------

    @property
    def indices(self) -> np.ndarray:
        """Positions of the spectra shown."""
        if self.selected is None:
            return np.arange(len(self))
        return window_indices(self.comp, self.selected, self.settings.width,
                              unit=self.settings.unit)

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

    def line(self, species: str) -> WindowLine:
        """The York line of what is selected; its error for the series is the jackknife's."""
        row = (self._series[species] if self.selected is None
               else self.moving[species].table.iloc[self.selected])
        err = (self.analysis.ratios.loc[species, "series_line_err"] if self.selected is None
               else row["slope_err"])
        return WindowLine(*(float(v) for v in (row["slope"], err, row["intercept"],
                                               row["mswd"])))

    def pooled(self, species: str) -> tuple[float, float]:
        """The series' pooled ratio and its error: the ones to quote."""
        r = self.analysis.ratios.loc[species]
        return float(r["pooled"]), float(r["pooled_err"])

    @property
    def mass(self) -> bool:
        """Whether the fractions are by mass (fewer than two gases)."""
        return len(self.analysis.molar_gases) < 2

    def fractions(self) -> pd.DataFrame:
        """Fraction columns of ``Composition.ratios`` for the selected window."""
        t = self.analysis.moving.table.iloc[self.selected]
        return pd.DataFrame({out: [t[f"{g}_{col}"] for g in self.analysis.gases]
                             for out, col in (("fraction", "frac"),
                                              ("fraction_err", "frac_err"),
                                              ("mass_fraction", "mfrac"),
                                              ("mass_fraction_err", "mfrac_err"))},
                            index=self.analysis.gases, dtype=float)

    # ------------------------------------------------------------------
    # Text
    # ------------------------------------------------------------------

    def title(self) -> str:
        """The series, or the selected window's span."""
        idx, t = self.indices, self.comp.time
        head = f"Composition of {self.analysis.label}"
        if t.isna().any():
            span = "" if self.selected is None else f", spectrum {self.selected + 1}"
        else:
            fmt = "%H:%M:%S"
            span = f", {t[idx[0]]:%Y-%m-%d} {t[idx[0]].strftime(fmt)}-{t[idx[-1]].strftime(fmt)}"
        what = "whole series" if self.selected is None else f"{self.width_label} window"
        chi2 = ("" if self.selected is None else
                f", reduced χ² {self.analysis.moving.table['reduced_chi2'].iloc[self.selected]:.2g}")
        return f"{head}: {what}{span} ({len(idx)} spectra{chi2})"

    def summary(self) -> list[str]:
        """The numbers to quote, one line each, as in ``analysis.txt``."""
        a = self.analysis
        lines = [f"Ratios to {pretty(self.reference)} to quote (pooled)"]
        for g in self.species:
            lines.append(f"   {pretty(g)}   {_pm(*self.pooled(g))} {a.ratios.loc[g, 'unit']}")
        if "full_sun_pooled" in a.ratios:
            lines.append(f"From full-sun spectra (≥ {self.settings.min_visible:g})")
            for g in self.species:
                r = a.ratios.loc[g]
                lines.append(f"   {pretty(g)}   "
                             f"{_pm(r['full_sun_pooled'], r['full_sun_pooled_err'])} {r['unit']}")
        if a.tracers:
            lines.append(f"Left out: {', '.join(map(pretty, a.tracers))} (path tracer)")
        rank = a.rank.dropna(subset=["delta_chi2"])
        rank = rank[rank.index >= 2]
        if ((rank["delta_chi2"] / rank["delta_dof"]) > RANK_FLAG).any():
            lines.append("More than one source, or errors too small")
        return lines


def _pm(value: float, err: float) -> str:
    if not np.isfinite(value):
        return "not determined"
    return f"{value:.4g}" + (f" ± {err:.2g}" if np.isfinite(err) else "")
