"""
Atmosphere profiles adjusted to the day.

``*GEOMETRY sounding`` chooses the source; the measurements at the observer
(``obs_temp``, ``obs_pres``, ``obs_rh``, or the median of ``obs_log``;
:mod:`plumeIR.atmosphere.observer`) then always move it to the observer
(:func:`plumeIR.atmosphere.profile.adjust_to_observer`).
:func:`prepare_profile` builds the profile, writes it to the cache and
returns the geometry with ``atm_path`` pointing at it, so every later step
(slant tables, emission layers, plume temperature) uses it unchanged.

=============  ==========================================================
``None``       ``atm_path`` (default), as it is when nothing is measured
``<file>``     a sounding file merged into ``atm_path``
``auto``       the sounding nearest ``lat``/``lon`` and the series' median
               time, downloaded (:mod:`plumeIR.atmosphere.fetch`)
=============  ==========================================================

(``surface``, the climatology moved to the observer, was removed on
2026-12-16: it is ``None`` with measurements.)
"""

from __future__ import annotations

import logging
from dataclasses import dataclass, field, replace
from datetime import datetime
from pathlib import Path
from statistics import median
from typing import Sequence

from plumeIR.atmosphere.fetch import SoundingChoice, find_sounding
from plumeIR.atmosphere.profile import (
    adjust_to_observer, check_profile, extend_to, merge_sounding, write_profile,
)
from plumeIR.atmosphere.sounding import Sounding, SoundingError, read_sounding

__all__ = ["ProfileRecord", "Sounding", "SoundingChoice", "SoundingError",
           "find_sounding", "prepare_profile", "read_sounding", "series_time"]

logger = logging.getLogger(__name__)


@dataclass(frozen=True)
class ProfileRecord:
    """
    How the run's profile was built, for ``summary.txt``.

    Attributes
    ----------
    mode : str
        ``'file'``, ``'auto'`` (a sounding) or ``'climatology'`` (``atm_path``
        moved to the observer measurements alone).
    climatology : Path
        The ``atm_path`` of the config.
    path : Path
        The profile built (content-hashed, in the cache).
    sounding_file : Path or None
        The sounding read.
    choice : SoundingChoice or None
        ``auto``: the station and launch chosen.
    info : dict
        The builder's numbers (offsets at the joins, levels kept; the
        observer offsets and the profile's own values at the observer).
    observer : dict
        The measurements the profile was moved to, by ``obs_*`` key (only
        those given).
    """

    mode: str
    climatology: Path
    path: Path
    sounding_file: Path | None = None
    choice: SoundingChoice | None = None
    info: dict = field(default_factory=dict)
    observer: dict = field(default_factory=dict)

    def summary_lines(self) -> list[str]:
        """Lines for ``summary.txt``."""
        lines = [f"Profile: {self.path.name} ({self.mode}), from {self.climatology}"]
        if self.choice is not None:
            c = self.choice
            lines.append(f"  sounding {c.station} {c.name}, {c.distance_km:.0f} km away, "
                         f"launched {c.launch:%Y-%m-%d %H} UTC ({c.offset_hours:+.1f} h): {c.url}")
        if self.sounding_file is not None:
            lines.append(f"  sounding file {self.sounding_file}")
        if self.observer:
            lines.append("  moved to " + ", ".join(f"{k} {_fmt(v)}"
                                                   for k, v in self.observer.items()))
        if self.info:
            lines.append("  " + ", ".join(f"{k} {_fmt(v)}" for k, v in self.info.items()))
        return lines


def _fmt(v: object) -> str:
    return f"{v:.4g}" if isinstance(v, float) else str(v)


def series_time(spectra: Sequence) -> datetime:
    """
    Median UTC time of the spectra.

    Raises
    ------
    SoundingError
        If no spectrum has a UTC time.
    """
    times = [s.time_utc for s in spectra if getattr(s, "time_utc", None) is not None]
    if not times:
        raise SoundingError(
            "sounding : auto needs the spectra's UTC times; none is known. Set "
            "*DATA utc_offset (the offset of the times written in the files)")
    t0 = min(times)
    return t0 + median(t - t0 for t in times)


def prepare_profile(geometry, spectra: Sequence, cache_dir: str | Path
                    ) -> tuple[object, ProfileRecord | None]:
    """
    Build the profile ``geometry.sounding`` and the observer measurements ask
    for.

    Parameters
    ----------
    geometry : EmissionGeometry or SolarGeometry
        Any other geometry, or one with neither a sounding nor a
        measurement, is returned unchanged.
    spectra : sequence of Spectrum
        With ``time_utc`` (for ``auto``).
    cache_dir : str or Path
        Reference cache directory: profiles go to ``profiles/``, downloads
        to ``soundings/``.

    Returns
    -------
    geometry
        With ``atm_path`` replaced by the profile built.
    ProfileRecord or None
        None when nothing was built.

    Raises
    ------
    SoundingError
        If the sounding cannot be found, read or merged.
    """
    from plumeIR.atmosphere.observer import KEY_OF, QUANTITIES
    from plumeIR.config.objects import EmissionGeometry, SolarGeometry
    if not isinstance(geometry, (EmissionGeometry, SolarGeometry)):
        return geometry, None
    mode_value = geometry.sounding
    measured = {q: getattr(geometry, KEY_OF[q]) for q in QUANTITIES}
    if mode_value is None and all(v is None for v in measured.values()):
        return geometry, None
    from rfmwrapper import readAtm

    from plumeIR import __version__
    cache = Path(cache_dir)
    clim_path = Path(geometry.atm_path)
    clim = readAtm(str(clim_path))
    if "H2O" not in clim:
        raise SoundingError(f"The climatology {clim_path.name} has no H2O profile")
    lat = geometry.lat
    choice = None
    snd_file = None
    header = [f"plumeIR {__version__}: profile built from {clim_path.name}"]
    info: dict = {}

    if mode_value is None:
        mode, atm, taper = "climatology", clim, "tropopause"
    else:
        mode = str(mode_value).strip().lower()
        if mode == "auto":
            choice = find_sounding(lat, geometry.lon, series_time(spectra), cache,
                                   max_km=geometry.sounding_max_km,
                                   max_hours=geometry.sounding_max_hours)
            snd_file = choice.path
        else:
            mode = "file"
            snd_file = Path(mode_value)
        snd = read_sounding(snd_file)
        atm, info = merge_sounding(clim, snd, lat)
        atm = extend_to(atm, geometry.obs_height, lat)
        taper = "boundary"
        header.append(f"merged with sounding {snd_file.name}"
                      + (f" ({choice.station} {choice.name}, {choice.launch:%Y-%m-%d %H} UTC)"
                         if choice else ""))
    atm, moved = adjust_to_observer(
        atm, geometry.obs_height, lat, temp=measured["temp"], rh=measured["rh"],
        pres=measured["pres"], temp_taper=taper)
    observer = {KEY_OF[q]: v for q, v in measured.items() if v is not None}
    if observer:
        header.append(f"moved to the observer at {geometry.obs_height} km: "
                      + ", ".join(f"{k} {v:g}" for k, v in observer.items()))
    check_profile(atm)
    path = write_profile(atm, cache / "profiles", header)
    logger.info("Profile written: %s", path)
    record = ProfileRecord(mode=mode, climatology=clim_path, path=path,
                           sounding_file=snd_file, choice=choice,
                           info={**info, **moved}, observer=observer)
    return replace(geometry, atm_path=path), record
