"""
Points coloured by a quantity, with a colour bar: shared by the gas-ratio
panels (``*PLOT color_by``), the composition analysis and the Xgas figures.

:func:`point_colors` turns a :class:`~plumeIR.quantities.Quantity` (which a
``color_by`` name resolves to) into a :class:`PointColors`: one value per
spectrum on one norm, so that every panel drawn from it and the colour bar
agree.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import TYPE_CHECKING

import cmcrameri.cm as cmc
import matplotlib.dates as mdates
import numpy as np
from matplotlib.cm import ScalarMappable
from matplotlib.colors import Normalize

from plumeIR.exceptions import PlumeIRError
from plumeIR.plotting.time_axis import concise_dates

if TYPE_CHECKING:
    from matplotlib.colorbar import Colorbar
    from matplotlib.figure import Figure

    from plumeIR.quantities import Quantity

#: Spectra without a value (no sun fraction, a failed fit) are grey.
CONTINUOUS_CMAP = cmc.batlow.with_extremes(bad="0.7")
#: Error bars and key entries of points coloured by a quantity.
NEUTRAL = "0.6"
#: Percentiles of a quantity at the ends of its colour scale, so that a few
#: outlying fits do not take up most of it.
SCALE_PERCENTILES: tuple[float, float] = (2.0, 98.0)


@dataclass(frozen=True)
class PointColors:
    """
    One colour value per spectrum.

    Attributes
    ----------
    values : np.ndarray
        Shape ``(n_spectra,)``; NaN is drawn grey.
    label : str
        Of the colour bar.
    norm : Normalize
    is_time : bool
        The values are Matplotlib dates.
    extend : str
        Ends of the colour bar with values beyond them (``Figure.colorbar``).
    """
    values:  np.ndarray
    label:   str
    norm:    Normalize
    is_time: bool = False
    extend:  str = "neither"

    @property
    def rgba(self) -> np.ndarray:
        """Colours, shape ``(n_spectra, 4)``."""
        return CONTINUOUS_CMAP(self.norm(np.ma.masked_invalid(self.values)))


def point_colors(quantity: "Quantity",
                 limits: tuple[float, float] | None = None) -> PointColors | None:
    """
    The colours of a quantity's values.

    The scale runs over the 2nd-98th percentiles of the values, over 0-1 for
    the sun fraction (so figures can be compared), and over the whole range
    for times.

    Parameters
    ----------
    quantity : Quantity
    limits : (float, float) or None
        Ends of the scale instead.

    Returns
    -------
    PointColors or None
        ``None`` when no spectrum has a value.

    Raises
    ------
    PlumeIRError
        For limits on times, or not in order.
    """
    if limits is not None and (quantity.is_time or not limits[0] < limits[1]):
        raise PlumeIRError("a colour range needs two increasing numbers, and not "
                           f"times: {limits} for {quantity.name}")
    if not quantity.has_values:
        return None
    if quantity.name == "time":
        values = mdates.date2num(quantity.values) if quantity.is_time else quantity.values
        norm, extend = Normalize(values.min(), values.max()), "neither"
    else:
        values = np.where(np.isfinite(quantity.values), quantity.values, np.nan)
        if quantity.is_fraction:
            norm, extend = Normalize(0.0, 1.0), "neither"
        else:
            norm = Normalize(*np.nanpercentile(values, SCALE_PERCENTILES))
            extend = "both"
    if limits is not None:
        norm, extend = Normalize(*limits), "both"
    return PointColors(values=values, label=quantity.axis_label, norm=norm,
                       is_time=quantity.is_time, extend=extend)


def add_colorbar(fig: "Figure", axes, norm: Normalize, label: str, is_time: bool = False,
                 **kwargs) -> "Colorbar":
    """
    A colour bar of :data:`CONTINUOUS_CMAP` beside ``axes``.

    Parameters
    ----------
    fig : Figure
    axes : Axes or sequence of Axes
    norm, label, is_time
        As in :class:`PointColors`.
    **kwargs
        For ``Figure.colorbar``.
    """
    cb = fig.colorbar(ScalarMappable(norm, CONTINUOUS_CMAP), ax=axes, label=label, pad=0.01,
                      **kwargs)
    if is_time:
        concise_dates(cb.ax.yaxis)
    return cb
