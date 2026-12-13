"""
Acquisition segments and the breaks of a line joining spectra.

A **segment** is a stretch of a series between pauses in the acquisition
(the package's terms: a *run* processes a *series*).  A pause is found from the acquisition times
alone: a step longer than ``factor`` times the median of the steps before
it (developer, 2026-12-11).

- The steps are those between **acquired** spectra, every one the series
  holds, including those skipped by the preprocessing (solar, too little
  sun), so a skipped stretch is never read as a pause.
- The reference is the median of the last ``window`` steps, so a change of
  cadence (different co-adds) is followed within about ``window / 2`` steps.
- The first ``warmup`` steps are judged against the median of those first
  steps, applied backwards: a pause in the first minute of a series is
  still found.  With fewer than 3 steps there is no cadence to judge by.
- A decision never depends on what a plot shows (a scroll window, a zoom,
  a selection): it is a property of the series.

The thresholds come from every results folder at hand (surveyed
2026-12-11): between acquired spectra, steps that are not
pauses reach 1.2 times the median, real pauses 23-73 times.

A **line break** is where a line joining the drawn spectra stops: at a
pause, and wherever two spectra drawn one after the other were not acquired
one after the other (skipped, failed, or dropped by a selection), see
:func:`line_breaks`.
"""
from __future__ import annotations

from collections.abc import Sequence

import logging

import numpy as np

logger = logging.getLogger(__name__)

#: A step longer than this many times the reference median is a pause.
PAUSE_FACTOR = 5.0
#: Steps in the rolling median a step is compared with.
PAUSE_WINDOW = 50
#: Steps judged against the median of the series' first steps.
PAUSE_WARMUP = 10
#: Fewest steps that give a cadence to judge by.
MIN_STEPS = 3


def _steps(times: np.ndarray) -> np.ndarray | None:
    """Steps [s] between consecutive times; ``None`` if they cannot be judged."""
    t = np.asarray(times)
    if t.dtype.kind != "M" or len(t) < 2 or np.isnat(t).any():
        return None
    return np.diff(t).astype("timedelta64[ns]").astype(float) / 1e9


def acquisition_pauses(
    times: np.ndarray,
    *,
    factor: float = PAUSE_FACTOR,
    window: int = PAUSE_WINDOW,
    warmup: int = PAUSE_WARMUP,
    gap: float | None = None,
) -> np.ndarray:
    """
    Which steps between acquired spectra are pauses.

    Parameters
    ----------
    times : np.ndarray of datetime64, shape (n,)
        Acquisition times of every spectrum of the series, in acquisition
        order.  Anything else (spectrum numbers, a missing time) gives no
        pauses.
    factor : float
        A step longer than ``factor`` times the reference median is a pause.
    window : int
        Steps in the rolling median (the steps just before the one judged).
    warmup : int
        The first ``warmup`` steps are judged against the median of the
        series' first ``warmup`` steps (all of them if fewer).
    gap : float or None
        A fixed threshold [s] instead of the rule.

    Returns
    -------
    np.ndarray of bool, shape (n - 1,)
        ``True`` where the step from spectrum ``i`` to ``i + 1`` is a pause.

    Raises
    ------
    ValueError
        If ``factor`` is not above 1, or ``window`` or ``warmup`` is not
        positive.
    """
    if factor <= 1 or window < 1 or warmup < 1:
        raise ValueError(f"acquisition_pauses: factor must be > 1 and window, warmup "
                         f">= 1 (got {factor}, {window}, {warmup})")
    dt = _steps(times)
    n = max(len(np.asarray(times)) - 1, 0)
    if dt is None:
        return np.zeros(n, dtype=bool)
    if gap is not None:
        return dt > gap
    if len(dt) < MIN_STEPS:
        return np.zeros(n, dtype=bool)
    ref = np.empty(len(dt))
    head = min(warmup, len(dt))
    ref[:head] = np.median(dt[:head])
    # From the warm-up on: the median of up to `window` steps before each one.
    for i in range(head, min(window, len(dt))):
        ref[i] = np.median(dt[:i])
    if len(dt) > window:
        start = max(window, head)
        rolling = np.median(np.lib.stride_tricks.sliding_window_view(dt[:-1], window), axis=1)
        ref[start:] = rolling[start - window:]
    return dt > factor * ref


def acquisition_segments(times: np.ndarray, **rule) -> np.ndarray:
    """
    Segment number of every acquired spectrum: a new segment after each pause.

    Parameters
    ----------
    times : np.ndarray of datetime64, shape (n,)
        As :func:`acquisition_pauses`.
    **rule
        ``factor``, ``window``, ``warmup``, ``gap`` of :func:`acquisition_pauses`.

    Returns
    -------
    np.ndarray of int, shape (n,)
        0 for the first segment, rising by one at each pause.
    """
    pauses = acquisition_pauses(times, **rule)
    return np.concatenate([[0], np.cumsum(pauses)]).astype(int)[:len(np.asarray(times))]


def _acquired_list(ids: Sequence[str], acquired: Sequence[str] | None) -> list[str]:
    """
    Every acquired spectrum; ``ids`` themselves if ``acquired`` is ``None``
    or does not hold all of them (a list from another source, which is
    never mixed in).
    """
    ids = [str(s) for s in ids]
    if acquired is None:
        return ids
    every = [str(s) for s in acquired]
    if not set(ids) <= set(every):
        logger.debug("acquired spectra do not hold every spectrum drawn; judged on these alone")
        return ids
    return every


def _rank_and_segment(ids: Sequence[str], acquired: Sequence[str] | None, times_of,
                      **rule) -> tuple[np.ndarray, np.ndarray]:
    """
    Of each of ``ids``: its rank among every acquired spectrum in time
    order, and its segment.  Without times, the acquired list's own order
    and one segment.
    """
    every = _acquired_list(ids, acquired)
    position = {s: k for k, s in enumerate(every)}
    k = np.array([position[str(s)] for s in ids], dtype=int)
    t = times_of(every)
    if t is None:
        return k, np.zeros(len(k), dtype=int)
    by_time = np.argsort(t, kind="stable")
    rank = np.empty(len(every), dtype=int)
    rank[by_time] = np.arange(len(every))
    seg = np.empty(len(every), dtype=int)
    seg[by_time] = acquisition_segments(t[by_time], **rule)
    return rank[k], seg[k]


def segments_of(ids: Sequence[str], acquired: Sequence[str] | None, times_of,
                **rule) -> np.ndarray:
    """
    Segment number of the spectra ``ids``, judged on every acquired spectrum.

    Parameters
    ----------
    ids : sequence of str
        The spectra wanted (e.g. those fitted).
    acquired : sequence of str or None
        Every acquired spectrum of the series, used when it holds all of
        ``ids``; otherwise, or if ``None``, ``ids`` alone.
    times_of : callable
        Spectrum ids to their times (``plumeIR.quantities.spectrum_times``),
        ``None`` when they are not times.
    **rule
        As :func:`acquisition_pauses`.

    Returns
    -------
    np.ndarray of int, shape (len(ids),)
    """
    return _rank_and_segment(ids, acquired, times_of, **rule)[1]


def line_breaks(drawn: Sequence[str], acquired: Sequence[str] | None, times_of,
                **rule) -> np.ndarray:
    """
    Where a line joining the drawn spectra stops.

    Parameters
    ----------
    drawn : sequence of str
        Ids of the spectra drawn, in the order the line visits them (time).
    acquired : sequence of str or None
        Every acquired spectrum of the series (skipped ones included);
        ``drawn`` if ``None``, which leaves only the pauses between them.
    times_of : callable
        As :func:`segments_of`.
    **rule
        As :func:`acquisition_pauses`.

    Returns
    -------
    np.ndarray of int
        Index (into ``drawn``) of each spectrum that starts a new stretch of
        line: after a pause, or where the spectrum acquired just before it
        is not the one drawn just before it.
    """
    if len(drawn) < 2:
        return np.array([], dtype=int)
    rank, seg = _rank_and_segment(drawn, acquired, times_of, **rule)
    return np.flatnonzero((np.diff(rank) != 1) | (np.diff(seg) != 0)) + 1
