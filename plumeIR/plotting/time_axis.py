"""
Time axes, shared by every plotting module.

Clock times are the instrument's as stamped in the spectra, with no time zone
applied, unless a figure says UTC.
"""

from __future__ import annotations

from typing import TYPE_CHECKING

import matplotlib.dates as mdates
import numpy as np
import pandas as pd

from plumeIR.exceptions import PlumeIRError

if TYPE_CHECKING:
    from matplotlib.axes import Axes
    from matplotlib.axis import Axis

TIME_MODES: tuple[str, ...] = ("clock", "elapsed")


def concise_dates(axis: "Axis") -> None:
    """Compact, self-adjusting date ticks on an axis of Matplotlib dates."""
    locator = mdates.AutoDateLocator()
    axis.set_major_locator(locator)
    axis.set_major_formatter(mdates.ConciseDateFormatter(locator))


def time_values(time: pd.DatetimeIndex, mode: str = "clock",
                t0: pd.Timestamp | None = None) -> tuple[np.ndarray, float | None]:
    """
    Plot coordinates of acquisition times.

    Parameters
    ----------
    time : pandas.DatetimeIndex
    mode : {'clock', 'elapsed'}
    t0 : pandas.Timestamp or None
        Origin for ``'elapsed'``; the first time when ``None``.

    Returns
    -------
    x : numpy.ndarray
        Matplotlib date numbers (clock), minutes since ``t0`` (elapsed), or
        the position (no times).
    per_minute : float or None
        Units of ``x`` per minute; ``None`` when ``x`` is a position.

    Raises
    ------
    PlumeIRError
        For an unknown mode.
    """
    if mode not in TIME_MODES:
        raise PlumeIRError(f"time must be one of {TIME_MODES}, got {mode!r}")
    time = pd.DatetimeIndex(time)
    if len(time) == 0 or time.isna().any():
        return np.arange(len(time), dtype=float), None
    if mode == "clock":
        return mdates.date2num(time.to_numpy()), 1.0 / 1440.0
    origin = time.min() if t0 is None else pd.Timestamp(t0)
    return (time - origin).total_seconds().to_numpy(float) / 60.0, 1.0


def format_time_axis(ax: "Axes", mode: str, per_minute: float | None) -> None:
    """Locator, formatter and label for an axis drawn by :func:`time_values`."""
    if per_minute is None:
        ax.set_xlabel("Spectrum number")
    elif mode == "clock":
        concise_dates(ax.xaxis)
        ax.set_xlabel("Time (instrument clock)")
    else:
        ax.set_xlabel("Elapsed time [min]")


def break_segments(x: np.ndarray, segment: np.ndarray, *ys: np.ndarray) -> list[np.ndarray]:
    """``x`` and ``ys`` with a NaN inserted at every change of segment."""
    cut = np.flatnonzero(np.diff(segment) != 0) + 1
    return [np.insert(np.asarray(a, float), cut, np.nan) for a in (x, *ys)]
