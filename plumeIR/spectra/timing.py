"""
UTC times of the spectra, from the recorded times and the ``*DATA`` keys.

A spectrometer has no clock of its own: the files carry the acquisition
computer's time (MIDAC) or UTC (Bruker OPUS, whose ``TIM`` agrees with its
Unix start time ``SRT``; the ``(GMT+n)`` after it is the computer's zone
label).  ``*DATA utc_offset`` is the UTC offset of the times as written in
the files and overrides what the files state; ``clock_offset_s`` corrects a
drifted clock.

    time_utc = recorded − utc_offset + clock_offset_s (+ duration/2)

The half duration refers the time to mid-acquisition where the file records
the duration (Bruker ``DUR``); MIDAC files do not, and whether their time
marks the start or the end of the acquisition is not recorded either (8 scans
take ~5.7 s, ~0.01° of solar elevation).
"""

from __future__ import annotations

import logging
from dataclasses import replace
from datetime import timedelta, timezone

from plumeIR.spectra.spectrum import Spectrum

logger = logging.getLogger(__name__)


def utc_time(spectrum: Spectrum, utc_offset: float | None,
             clock_offset_s: float = 0.0):
    """
    UTC time of one spectrum, or ``None`` when its zone is unknown.

    Parameters
    ----------
    spectrum : Spectrum
        With ``timestamp`` as recorded and, where the file states it,
        ``recorded_utc_offset`` and ``duration_s``.
    utc_offset : float or None
        ``*DATA utc_offset`` [h]; overrides ``recorded_utc_offset``.
    clock_offset_s : float
        ``*DATA clock_offset_s`` [s].

    Returns
    -------
    datetime or None
        Timezone-aware UTC time at mid-acquisition where the duration is
        known, else at the recorded time.
    """
    offset = utc_offset if utc_offset is not None else spectrum.recorded_utc_offset
    if spectrum.timestamp is None or offset is None:
        return None
    t = spectrum.timestamp - timedelta(hours=offset) + timedelta(seconds=clock_offset_s)
    if spectrum.duration_s is not None:
        t = t + timedelta(seconds=0.5 * spectrum.duration_s)
    return t.replace(tzinfo=timezone.utc)


def assign_utc_times(spectra: list[Spectrum], utc_offset: float | None,
                     clock_offset_s: float = 0.0) -> list[Spectrum]:
    """
    Set ``time_utc`` on every spectrum.

    Logs once per run: where ``utc_offset`` overrides a zone the files
    state differently (a warning), where the zone is unknown (times stay as
    recorded, ``time_utc`` is None), and where the duration is not recorded.

    Parameters
    ----------
    spectra : list of Spectrum
    utc_offset : float or None
        ``*DATA utc_offset`` [h].
    clock_offset_s : float
        ``*DATA clock_offset_s`` [s].

    Returns
    -------
    list of Spectrum
        New spectra with ``time_utc`` set; the inputs are not modified.
    """
    out = [replace(s, time_utc=utc_time(s, utc_offset, clock_offset_s))
           for s in spectra]

    overridden = [s for s in spectra if utc_offset is not None
                  and s.recorded_utc_offset is not None
                  and s.recorded_utc_offset != utc_offset]
    if overridden:
        logger.warning(
            "utc_offset %+g h overrides the zone stated in %d file(s) (%+g h, "
            "e.g. '%s'): their times are shifted accordingly",
            utc_offset, len(overridden), overridden[0].recorded_utc_offset,
            overridden[0].filename.name)
    unknown = sum(1 for s, o in zip(spectra, out)
                  if s.timestamp is not None and o.time_utc is None)
    if unknown:
        logger.info("Time zone unknown for %d spectra (set *DATA utc_offset): "
                    "times are reported as recorded", unknown)
    no_duration = sum(1 for o in out if o.time_utc is not None and o.duration_s is None)
    if no_duration:
        logger.info("Acquisition duration not recorded for %d spectra: "
                    "time_utc is the recorded time, not mid-acquisition",
                    no_duration)
    if clock_offset_s:
        logger.info("Clock corrected by %+g s (clock_offset_s)", clock_offset_s)
    return out
