"""
Find and download a radiosonde sounding near a site and time.

Source: the University of Wyoming upper-air archive (no account).  Two
requests of its ``/wsgi/`` service, both verified 2026-12-01:

- ``sounding_json?datetime=YYYY-MM-DD HH:00:00`` lists every sounding the
  archive holds for that launch time: station id, name, position, source
  (``BUFR``, ``FM35`` TEMP, ``FM37`` dropsonde).  It is the station list:
  NOAA's IGRA2 list, the first candidate, does not hold Keflavík (04018),
  which the archive serves.
- ``sounding?datetime=...&id=<station>&src=<source>&type=TEXT:CSV`` returns
  one sounding as CSV (:mod:`plumeIR.atmosphere.sounding`).

**Choice:** synoptic launch times (00, 06, 12, 18 UTC) within ``max_hours``
of the series, nearest in time first; at the first time that has one, the
nearest station within ``max_km``.  Dropsondes are skipped.  One sounding per
run, no interpolation between launches.

**Robustness:** the service answers "503 server too busy" often; each request
is retried with a growing pause.  Everything downloaded is cached under
``<cache_dir>/soundings/`` (past soundings do not change), so a rerun makes
no request.  When the service cannot be reached the error gives the URL to
fetch by hand and the key to point at the file (``*GEOMETRY sounding``).
"""

from __future__ import annotations

import json
import logging
import time as _time
import urllib.error
import urllib.parse
import urllib.request
from dataclasses import dataclass
from datetime import datetime, timedelta, timezone
from pathlib import Path

import numpy as np

from plumeIR.atmosphere.sounding import SoundingError

logger = logging.getLogger(__name__)

WYOMING = "https://weather.uwyo.edu/wsgi/"
#: Synoptic launch hours tried [UTC].
LAUNCH_HOURS = (0, 6, 12, 18)
#: Sources accepted (dropsondes, FM37, are not fixed stations).
SOURCES = ("BUFR", "FM35")
#: Pauses between retries of a busy or failing request [s].
RETRY_WAITS = (10.0, 20.0, 40.0)
TIMEOUT_S = 60.0


@dataclass(frozen=True)
class SoundingChoice:
    """
    A sounding chosen for a site and time.

    Attributes
    ----------
    path : Path
        The downloaded (cached) CSV.
    station : str
        WMO station id.
    name : str
        Station name.
    lat, lon : float
        Station position [degrees].
    distance_km : float
        From the site.
    launch : datetime
        Nominal launch time, UTC.
    offset_hours : float
        Launch minus the series time.
    url : str
        Where it was downloaded from.
    """

    path: Path
    station: str
    name: str
    lat: float
    lon: float
    distance_km: float
    launch: datetime
    offset_hours: float
    url: str


def distance_km(lat1: float, lon1: float, lat2: np.ndarray, lon2: np.ndarray) -> np.ndarray:
    """Great-circle distance on a 6371 km sphere [km]."""
    p1, p2 = np.radians(lat1), np.radians(np.asarray(lat2, float))
    dl = np.radians(np.asarray(lon2, float) - lon1)
    a = np.sin((p2 - p1) / 2) ** 2 + np.cos(p1) * np.cos(p2) * np.sin(dl / 2) ** 2
    return 2 * 6371.0 * np.arcsin(np.sqrt(np.clip(a, 0.0, 1.0)))


def launch_times(when: datetime, max_hours: float) -> list[datetime]:
    """
    Synoptic launch times within ``max_hours`` of ``when``, nearest first
    (earlier first on a tie).
    """
    when = when.astimezone(timezone.utc)
    day = when.replace(hour=0, minute=0, second=0, microsecond=0)
    out = []
    for d in range(-int(np.ceil(max_hours / 24)) - 1, int(np.ceil(max_hours / 24)) + 2):
        for h in LAUNCH_HOURS:
            t = day + timedelta(days=d, hours=h)
            if abs((t - when).total_seconds()) <= max_hours * 3600:
                out.append(t)
    return sorted(out, key=lambda t: (abs((t - when).total_seconds()), t))


def sounding_url(station: str, launch: datetime, src: str | None = None) -> str:
    """URL of one sounding as CSV."""
    q = {"datetime": launch.strftime("%Y-%m-%d %H:%M:%S"), "id": station,
         "type": "TEXT:CSV"}
    if src:
        q["src"] = src
    return WYOMING + "sounding?" + urllib.parse.urlencode(q)


def _get(url: str) -> bytes | None:
    """
    GET with retries; None for 404 (nothing at that time).

    Raises
    ------
    SoundingError
        If every attempt fails.
    """
    from plumeIR import __version__
    req = urllib.request.Request(url, headers={"User-Agent": f"plumeIR/{__version__}"})
    last = ""
    for attempt, wait in enumerate((0.0, *RETRY_WAITS)):
        if wait:
            logger.info("Sounding service: %s; retrying in %.0f s", last, wait)
            _time.sleep(wait)
        try:
            with urllib.request.urlopen(req, timeout=TIMEOUT_S) as resp:
                return resp.read()
        except urllib.error.HTTPError as exc:
            if exc.code == 404:
                return None
            last = f"HTTP {exc.code}"
        except (urllib.error.URLError, TimeoutError, OSError) as exc:
            last = str(getattr(exc, "reason", exc))
    raise SoundingError(f"{url} failed after {1 + len(RETRY_WAITS)} attempts ({last})")


def available(launch: datetime, cache_dir: Path) -> list[dict]:
    """
    Soundings the archive holds at a launch time (cached).

    Returns
    -------
    list of dict
        ``stationid``, ``name``, ``lat``, ``lon``, ``src``.
    """
    cache = cache_dir / f"wyoming_available_{launch:%Y%m%d%H}.json"
    if cache.exists():
        return json.loads(cache.read_text())
    url = WYOMING + "sounding_json?" + urllib.parse.urlencode(
        {"datetime": launch.strftime("%Y-%m-%d %H:%M:%S")})
    body = _get(url)
    stations = json.loads(body).get("stations", []) if body else []
    cache.parent.mkdir(parents=True, exist_ok=True)
    cache.write_text(json.dumps(stations))
    return stations


def download(station: str, launch: datetime, src: str | None, cache_dir: Path) -> Path | None:
    """
    One sounding as CSV, from the cache or the archive.

    Returns
    -------
    Path or None
        None if the archive has no data for it.
    """
    cache = cache_dir / f"wyoming_{station}_{launch:%Y%m%d%H}.csv"
    if cache.exists():
        return cache
    body = _get(sounding_url(station, launch, src))
    if not body or b"pressure_hPa" not in body.splitlines()[0] or len(body.splitlines()) < 3:
        return None
    cache.parent.mkdir(parents=True, exist_ok=True)
    tmp = cache.with_suffix(".tmp")
    tmp.write_bytes(body)
    tmp.replace(cache)
    return cache


def find_sounding(lat: float, lon: float, when: datetime, cache_dir: str | Path, *,
                  max_km: float = 300.0, max_hours: float = 12.0) -> SoundingChoice:
    """
    The sounding nearest a site and time.

    Parameters
    ----------
    lat, lon : float
        Site position [degrees].
    when : datetime
        Series time (timezone-aware; the median of the spectra's UTC times).
    cache_dir : str or Path
        Downloads go to ``<cache_dir>/soundings/``.
    max_km : float
        Farthest station accepted.
    max_hours : float
        Farthest launch from ``when`` accepted.

    Returns
    -------
    SoundingChoice

    Raises
    ------
    SoundingError
        If no sounding qualifies, or the archive cannot be reached; the
        message says how to supply one by hand.
    """
    cache = Path(cache_dir) / "soundings"
    times = launch_times(when, max_hours)
    for launch in times:
        try:
            stations = [s for s in available(launch, cache) if s.get("src") in SOURCES]
        except SoundingError as exc:
            raise SoundingError(_manual(exc, lat, lon, launch)) from exc
        if not stations:
            continue
        d = distance_km(lat, lon, [s["lat"] for s in stations], [s["lon"] for s in stations])
        for i in np.argsort(d, kind="stable"):
            if d[i] > max_km:
                break
            s = stations[i]
            try:
                path = download(s["stationid"], launch, s.get("src"), cache)
            except SoundingError as exc:
                raise SoundingError(_manual(exc, lat, lon, launch, s["stationid"],
                                            s.get("src"))) from exc
            if path is None:
                continue
            choice = SoundingChoice(
                path=path, station=s["stationid"], name=s.get("name", ""),
                lat=float(s["lat"]), lon=float(s["lon"]), distance_km=float(d[i]),
                launch=launch, offset_hours=(launch - when).total_seconds() / 3600,
                url=sounding_url(s["stationid"], launch, s.get("src")))
            logger.info("Sounding: %s %s, %.0f km away, launched %s UTC (%+.1f h)",
                        choice.station, choice.name, choice.distance_km,
                        f"{launch:%Y-%m-%d %H}", choice.offset_hours)
            return choice
    raise SoundingError(
        f"No sounding within {max_km:g} km of ({lat:.3f}, {lon:.3f}) and "
        f"{max_hours:g} h of {when:%Y-%m-%d %H:%M} UTC in the University of "
        f"Wyoming archive (launch times tried: "
        f"{', '.join(f'{t:%d %H}Z' for t in times)}). Widen *GEOMETRY "
        f"sounding_max_km / sounding_max_hours, give a sounding file "
        f"(sounding : <file>), or use surface observations (sounding : surface).")


def _manual(exc: Exception, lat: float, lon: float, launch: datetime,
            station: str | None = None, src: str | None = None) -> str:
    where = (sounding_url(station, launch, src) if station else
             "https://weather.uwyo.edu/upperair/sounding.shtml")
    return (f"The University of Wyoming sounding archive could not be reached "
            f"({exc}). Download the sounding by hand from {where} "
            f"(CSV, or the text list), save it, and set *GEOMETRY sounding to "
            f"the file.")
