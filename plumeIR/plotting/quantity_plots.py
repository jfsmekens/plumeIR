"""
What the plots of a finished series' quantities share (``plumeIR plot``, the
inspector): the display options, two columns in one unit, and the line
through two quantities.

The drawing is elsewhere: one quantity against another is
``plotting/scatter.py::plot_scatter`` (was ``scatter_figure`` here until
2026-12-10), against time ``plotting/series.py::plot_series`` (was
``series_figure`` and ``draw_series_panel`` here until 2026-12-11).
"""

from __future__ import annotations

from dataclasses import dataclass, replace

import numpy as np

from plumeIR.labels import COLUMN_UNITS
from plumeIR.quantities import Quantity
from plumeIR.regression import RatioFit, fit_ratio
from plumeIR.units import molec_cm2_to_g_m2


@dataclass(frozen=True)
class PlotOptions:
    """
    How plots of a finished series look (the GUI's, too).

    Attributes
    ----------
    color_by : str or None
        Name of a quantity, ``'species'``, or ``None`` for one colour.
    color_range : (float, float) or None
        Ends of the colour scale.
    errors : bool or None
        Draw 1σ errors; ``None``: on (``False`` leaves them out).
    regression : str or None
        ``'odr'``, ``'siegel'``, ``'theil'`` or ``'none'``; ``None``:
        ODR between two species, else none.
    overlay : bool
        A time series' quantities in one panel.
    join : bool
        A faint line joining a time series' consecutive spectra.
    utc : bool
        UTC time axis.
    """
    color_by:    str | None = None
    color_range: tuple[float, float] | None = None
    errors:      bool | None = None
    regression:  str | None = None
    overlay:     bool = False
    join:        bool = True
    utc:         bool = False


# =============================================================================
# One quantity against another
# =============================================================================

def same_units(x: Quantity, y: Quantity) -> tuple[Quantity, Quantity]:
    """
    Two columns in one unit: a gas beside an aerosol in g m⁻², as every ratio
    with an aerosol.  Anything else is returned as it is.
    """
    def mass(q: Quantity) -> Quantity:
        if q.is_mass_column:
            return q
        return replace(q, values=molec_cm2_to_g_m2(q.values, q.species),
                       errors=molec_cm2_to_g_m2(q.errors, q.species), unit=COLUMN_UNITS[True])

    if x.species and y.species and (x.is_mass_column or y.is_mass_column):
        return mass(x), mass(y)
    return x, y


def fit_line(x: Quantity, y: Quantity, method: str | None = None,
             correlation: np.ndarray | float = 0.0) -> RatioFit | None:
    """
    The line through two quantities' points.

    Parameters
    ----------
    x, y : Quantity
    method : str or None
        As :attr:`PlotOptions.regression`.
    correlation : np.ndarray or float
        Of the two errors (ODR).

    Returns
    -------
    RatioFit or None
        ``None`` when not asked for, or with too few points.
    """
    if method is None:
        method = "odr" if x.species and y.species else "none"
    if method == "none" or x.name == y.name:
        return None
    return fit_ratio(x.values, y.values, x.errors, y.errors, method, correlation)
