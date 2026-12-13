"""
plumeIR.analysis — composition analysis of finished series.

Reads results folders, never refits, imports no plotting module.
:func:`analyse_folder` analyses and writes the tables and the summary; the
figures are :func:`plumeIR.plotting.figure_sets.analysis_figures`.
"""

from plumeIR.analysis.change import ratio_change
from plumeIR.analysis.data import composition_table
from plumeIR.analysis.ratios import moving_ratio, pooled_ratio, series_ratios
from plumeIR.analysis.report import (
    AnalysisSettings, SeriesAnalysis, analyse_folder, analyse_series,
)

__all__ = [
    "AnalysisSettings", "SeriesAnalysis", "analyse_folder", "analyse_series",
    "composition_table", "moving_ratio", "pooled_ratio", "ratio_change", "series_ratios",
]
