"""
Which spectra of a finished series to show: conditions and a time range.

Conditions compare a quantity (``plumeIR.quantities``) with a number,
``FIT2_R2 > 0.9``; several must all hold.  A spectrum without a value (a failed
fit) meets none.  No Matplotlib, and nothing is evaluated as code.
"""

from __future__ import annotations

import operator
import re
from collections.abc import Sequence
from dataclasses import dataclass
from datetime import date, datetime, time, timedelta

import numpy as np

from plumeIR.exceptions import PlumeIRError
from plumeIR.quantities import QuantityError, QuantityTable, spectrum_times

_OPERATORS = {"<": operator.lt, "<=": operator.le, ">": operator.gt, ">=": operator.ge}
_CONDITION = re.compile(r"^\s*([^<>=]+?)\s*(<=|>=|<|>)\s*([^<>=]+?)\s*$")


class SelectionError(PlumeIRError):
    """A condition or time that cannot be read, or that leaves no spectrum."""


@dataclass(frozen=True)
class Condition:
    """``name op value``, e.g. ``FIT2_R2 > 0.9``."""
    name:  str
    op:    str
    value: float

    @classmethod
    def parse(cls, text: str) -> "Condition":
        """
        Read ``'NAME<VALUE'`` (``<``, ``<=``, ``>``, ``>=``).

        Raises
        ------
        SelectionError
        """
        m = _CONDITION.match(text)
        try:
            if m is None:
                raise ValueError
            value = float(m[3])
            if np.isnan(value):
                raise ValueError
        except ValueError:
            raise SelectionError(f"condition {text!r}: expected NAME<VALUE, with one of "
                                 f"{' '.join(_OPERATORS)} and a number, e.g. "
                                 f"'FIT0_R2>0.9'") from None
        return cls(m[1], m[2], value)

    def __str__(self) -> str:
        return f"{self.name} {self.op} {self.value:g}"


@dataclass(frozen=True)
class Selection:
    """
    The spectra to show.

    Attributes
    ----------
    keep : np.ndarray of bool
        One per spectrum.
    notes : tuple of str
        What was asked, e.g. ``('FIT2_R2 > 0.9',)``; empty for everything.
    """
    keep:  np.ndarray
    notes: tuple[str, ...] = ()

    def describe(self) -> str:
        """``'312 of 858 spectra: FIT2_R2 > 0.9'``, or ``'858 spectra'``."""
        n = len(self.keep)
        if not self.notes:
            return f"{n} spectra"
        return f"{int(self.keep.sum())} of {n} spectra: {', '.join(self.notes)}"


def _moment(text: str, times: np.ndarray, end: bool) -> np.datetime64:
    """
    A time on the series' clock: ``HH:MM[:SS]`` on its day, or an ISO date or
    date and time.  A date alone as the end (``end``) includes that day.
    """
    s = text.strip()
    try:
        if re.match(r"^\d{1,2}:", s):
            clock = time.fromisoformat(s if s[1] != ":" else "0" + s)
            days = np.unique(times.astype("datetime64[D]"))
            if len(days) > 1:
                raise SelectionError(f"time {text!r}: the series spans {days[0]} to {days[-1]}; "
                                     f"give the date too, e.g. {days[0]}T{s}")
            t = datetime.combine(days[0].astype(date), clock)
        else:
            t = datetime.fromisoformat(s)
            if end and len(s) <= 10:
                t += timedelta(days=1, microseconds=-1)
    except ValueError:
        raise SelectionError(f"time {text!r}: expected HH:MM[:SS], or a date and time such as "
                             f"2021-08-12T10:30") from None
    if t.tzinfo is not None:
        raise SelectionError(f"time {text!r}: give it on the instrument clock, without a zone")
    return np.datetime64(t, "ns")


def select_spectra(
    quantities: QuantityTable,
    ids: Sequence[str],
    where: Sequence[str] = (),
    start: str | None = None,
    stop: str | None = None,
) -> Selection:
    """
    Select spectra of a series.

    Parameters
    ----------
    quantities : QuantityTable
    ids : sequence of str
        The series' ``spectrum_id``.
    where : sequence of str
        Conditions, all of which must hold.
    start, stop : str or None
        Time range on the instrument clock, both ends included.

    Returns
    -------
    Selection

    Raises
    ------
    SelectionError
        If a condition or a time cannot be read, or nothing is left.
    QuantityError
        For an unknown or ambiguous name.
    """
    keep = np.ones(len(ids), dtype=bool)
    notes: list[str] = []
    for text in where:
        c = Condition.parse(text)
        q = quantities.resolve(c.name, ids)
        if q.name == "time":
            raise QuantityError(f"condition {text!r}: use a time range (--from, --to) instead")
        with np.errstate(invalid="ignore"):
            keep &= _OPERATORS[c.op](q.values, c.value)
        notes.append(str(Condition(q.name, c.op, c.value)))
    if start is not None or stop is not None:
        times = spectrum_times(ids)
        if times is None:
            raise SelectionError("the spectra have no times to select by")
        if start is not None:
            keep &= times >= _moment(start, times, end=False)
            notes.append(f"from {start}")
        if stop is not None:
            keep &= times <= _moment(stop, times, end=True)
            notes.append(f"to {stop}")
    if not keep.any():
        raise SelectionError(f"no spectrum meets {', '.join(notes) or 'nothing asked'}: "
                             f"the series has {len(ids)}")
    return Selection(keep, tuple(notes))


def find_spectrum(ids: Sequence[str], text: str) -> int:
    """
    One spectrum of a series, by number, id or time.

    Parameters
    ----------
    ids : sequence of str
        The series' ``spectrum_id``, in input order.
    text : str
        A spectrum's id as stored; else its 1-based number in input order
        (``1`` to ``len(ids)``, ``-1`` the last); else a time on the
        instrument clock (``HH:MM[:SS]`` or a date and time), which picks
        the spectrum nearest to it.

    Returns
    -------
    int
        Index of the spectrum, input order (0-based).

    Raises
    ------
    SelectionError
        If ``text`` is none of the three, or a number out of range.
    """
    s = text.strip()
    ids = list(ids)
    if not ids:
        raise SelectionError("the series has no spectra")
    if s in ids:
        return ids.index(s)
    if re.fullmatch(r"-?\d+", s):
        n = int(s)
        if not (1 <= n <= len(ids) or -len(ids) <= n <= -1):
            raise SelectionError(f"spectrum {n}: the series has {len(ids)} (1 to {len(ids)}, "
                                 f"or -1 for the last)")
        return n - 1 if n > 0 else len(ids) + n
    times = spectrum_times(ids)
    if times is None:
        raise SelectionError(f"spectrum {text!r}: not an id of the series, nor a number from 1 "
                             f"to {len(ids)}")
    t = _moment(s, times, end=False)
    return int(np.argmin(np.abs(times - t)))
