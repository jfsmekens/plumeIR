"""
What the analysis overview shows: the window selected in a series' analysis,
frozen and replaced on every change.

The numbers of each window are :class:`~plumeIR.analysis.windows.AnalysisWindows`;
this holds only which one is shown, as
:class:`~plumeIR.layouts.view_state.ViewState` does for the canvas.  A GUI
drives the same pair with its own controls.  Was the selection half of
``plotting/analysis_state.py::AnalysisState`` (until 2026-12-12).
"""

from __future__ import annotations

from dataclasses import dataclass

from plumeIR.analysis.windows import AnalysisWindows


@dataclass(frozen=True)
class OverviewState:
    """
    The window the overview shows.

    Attributes
    ----------
    selected : int or None
        Position of the spectrum whose window is shown; ``None`` for the
        whole series.
    """
    selected: int | None = None

    def select(self, windows: AnalysisWindows, k: int | None) -> "OverviewState":
        """The window around spectrum ``k`` (clipped), or the whole series."""
        return OverviewState(windows.clip(k))

    def step(self, windows: AnalysisWindows, delta: int) -> "OverviewState":
        """``delta`` spectra on; from the whole series, to its nearest end."""
        return OverviewState(windows.step(self.selected, delta))

    def step_window(self, windows: AnalysisWindows, direction: int) -> "OverviewState":
        """One window width on (at least one spectrum), forward or back."""
        return OverviewState(windows.step_window(self.selected, direction))
