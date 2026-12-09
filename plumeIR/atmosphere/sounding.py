"""
Radiosonde soundings: one container and the readers for it.

Two formats, both from the University of Wyoming archive
(https://weather.uwyo.edu/upperair/sounding.shtml), detected from the file:

- **CSV** (``type=TEXT:CSV`` of the ``/wsgi/sounding`` service), what
  :mod:`plumeIR.atmosphere.fetch` downloads.  Comma-separated, one header
  line naming quantity and unit (``pressure_hPa``, ``geopotential
  height_m``, ``temperature_C``, ``dew point temperature_C``, ``mixing
  ratio_g/kg``, ...); missing values are blank.
- **Text** (the older ``TEXT:LIST`` page saved as a file): a title line
  ``16429 LICT Trapani Observations at 12Z 15 Sep 2021``, a fixed-width table
  of 7-character columns between dashed lines (``PRES HGHT TEMP DWPT RELH
  MIXR ...``), then a "Station information and sounding indices" block with
  the station position and elevation.  Missing values are blank, so the table
  is cut by column, not split on whitespace.

Humidity is taken from the **dew point** where it is given: the vapour
pressure over water at the dew point (Bolton 1980, the convention the archive
uses) over the pressure is the H2O volume mixing ratio directly.  The archive
prints the mixing ratio to 0.01 g/kg (16 ppmv), which rounds the upper
troposphere to zero; the dew point, to 0.1 °C, keeps it.  The mixing ratio is
the fallback, converted from g per kg of dry air to a fraction of all
molecules.

Heights in both formats are **geopotential** metres; the builder rebuilds
geometric heights from pressure (:mod:`plumeIR.atmosphere.profile`).
"""

from __future__ import annotations

import logging
import re
from dataclasses import dataclass
from datetime import datetime, timezone
from pathlib import Path

import numpy as np

from plumeIR.exceptions import PlumeIRError

logger = logging.getLogger(__name__)

#: Molar mass ratio H2O / dry air (the mixing-ratio ε).
EPSILON = 18.015 / 28.964

#: Fixed column width of the Wyoming text table.
_TEXT_COL = 7


class SoundingError(PlumeIRError):
    """A sounding could not be read, found or downloaded."""


@dataclass(frozen=True)
class Sounding:
    """
    One radiosonde profile, levels ordered by decreasing pressure.

    Attributes
    ----------
    pres : np.ndarray
        Pressure [hPa], strictly decreasing, shape (n,).
    temp : np.ndarray
        Temperature [K], shape (n,).
    h2o : np.ndarray
        H2O volume mixing ratio [ppmv], NaN where no humidity was reported.
    hgt_gp : np.ndarray
        Geopotential height [m], NaN where not reported.
    time : datetime or None
        Launch (CSV) or nominal observation time (text), UTC.
    station : str or None
        Station identifier (WMO number or ICAO code).
    lat, lon : float or None
        Station position [degrees].
    elevation : float or None
        Station elevation [m].
    source : str
        File the sounding was read from.
    """

    pres: np.ndarray
    temp: np.ndarray
    h2o: np.ndarray
    hgt_gp: np.ndarray
    time: datetime | None = None
    station: str | None = None
    lat: float | None = None
    lon: float | None = None
    elevation: float | None = None
    source: str = ""

    @property
    def n_levels(self) -> int:
        """Number of levels."""
        return int(self.pres.size)


def saturation_vapour_pressure(temp_c: np.ndarray) -> np.ndarray:
    """
    Saturation vapour pressure over liquid water (Bolton 1980, eq. 10).

    Parameters
    ----------
    temp_c : np.ndarray
        Temperature (or dew point) [°C].

    Returns
    -------
    np.ndarray
        Vapour pressure [hPa].
    """
    t = np.asarray(temp_c, dtype=float)
    return 6.112 * np.exp(17.67 * t / (t + 243.5))


def h2o_ppmv(pres: np.ndarray, dewpoint_c: np.ndarray,
             mixr_gkg: np.ndarray) -> np.ndarray:
    """
    H2O volume mixing ratio from dew point, else from mixing ratio.

    Parameters
    ----------
    pres : np.ndarray
        Pressure [hPa].
    dewpoint_c : np.ndarray
        Dew point [°C], NaN where missing.
    mixr_gkg : np.ndarray
        Mixing ratio [g per kg of dry air], NaN where missing.

    Returns
    -------
    np.ndarray
        [ppmv] of all molecules; NaN where both are missing.
    """
    from_dew = saturation_vapour_pressure(dewpoint_c) / np.asarray(pres, float) * 1e6
    w = np.asarray(mixr_gkg, dtype=float) * 1e-3
    from_mixr = w / (w + EPSILON) * 1e6
    return np.where(np.isfinite(from_dew), from_dew, from_mixr)


def read_sounding(path: str | Path) -> Sounding:
    """
    Read a Wyoming sounding file, CSV or text (detected from the content).

    Parameters
    ----------
    path : str or Path
        The file.

    Returns
    -------
    Sounding

    Raises
    ------
    SoundingError
        If the format is not recognised or fewer than two levels carry
        pressure and temperature.
    """
    path = Path(path)
    try:
        text = path.read_text(errors="replace")
    except OSError as exc:
        raise SoundingError(f"Cannot read sounding '{path}': {exc}") from exc
    first = text.lstrip().splitlines()[0] if text.strip() else ""
    if "pressure_hPa" in first:
        snd = _read_csv(text, path)
    elif re.search(r"^\s*PRES\s+HGHT\s+TEMP", text, re.MULTILINE):
        snd = _read_text(text, path)
    else:
        raise SoundingError(
            f"'{path}' is not a sounding plumeIR can read: expected the "
            f"University of Wyoming CSV (header with 'pressure_hPa') or text "
            f"list (a 'PRES HGHT TEMP ...' table)")
    logger.info("Sounding %s: %d levels, %.0f-%.1f hPa%s", path.name,
                snd.n_levels, snd.pres[0], snd.pres[-1],
                f", station {snd.station}" if snd.station else "")
    return snd


def _finish(pres, hgt, temp_c, dew_c, mixr, path: Path, **meta) -> Sounding:
    """Drop unusable levels, order by pressure, convert units."""
    pres, hgt, temp_c, dew_c, mixr = (np.asarray(a, dtype=float)
                                      for a in (pres, hgt, temp_c, dew_c, mixr))
    keep = np.isfinite(pres) & np.isfinite(temp_c) & (pres > 0)
    dropped = int((~keep).sum())
    if dropped:
        logger.debug("%s: %d level(s) without pressure or temperature skipped",
                     path.name, dropped)
    pres, hgt, temp_c, dew_c, mixr = (a[keep] for a in (pres, hgt, temp_c, dew_c, mixr))
    order = np.argsort(-pres, kind="stable")
    pres, hgt, temp_c, dew_c, mixr = (a[order] for a in (pres, hgt, temp_c, dew_c, mixr))
    # Repeated pressures (a surface level reported twice) keep the first.
    unique = np.concatenate([[True], np.diff(pres) < 0])
    pres, hgt, temp_c, dew_c, mixr = (a[unique] for a in (pres, hgt, temp_c, dew_c, mixr))
    if pres.size < 2:
        raise SoundingError(
            f"'{path}': fewer than two levels with pressure and temperature")
    return Sounding(pres=pres, temp=temp_c + 273.15,
                    h2o=h2o_ppmv(pres, dew_c, mixr), hgt_gp=hgt,
                    source=str(path), **meta)


def _read_csv(text: str, path: Path) -> Sounding:
    lines = [ln for ln in text.strip().splitlines() if ln.strip()]
    header = [h.strip() for h in lines[0].split(",")]

    def column(prefix: str) -> np.ndarray:
        idx = [i for i, h in enumerate(header) if h.startswith(prefix)]
        if not idx:
            return np.full(len(lines) - 1, np.nan)
        out = []
        for ln in lines[1:]:
            cells = ln.split(",")
            cell = cells[idx[0]].strip() if idx[0] < len(cells) else ""
            out.append(float(cell) if cell else np.nan)
        return np.array(out)

    times = [ln.split(",")[0].strip() for ln in lines[1:]]
    time = None
    if times and times[0]:
        try:
            time = datetime.fromisoformat(times[0]).replace(tzinfo=timezone.utc)
        except ValueError:
            pass
    lat, lon = column("latitude"), column("longitude")
    return _finish(column("pressure_hPa"), column("geopotential height_m"),
                   column("temperature_C"), column("dew point temperature_C"),
                   column("mixing ratio_g/kg"), path, time=time,
                   lat=_first_finite(lat), lon=_first_finite(lon))


def _read_text(text: str, path: Path) -> Sounding:
    lines = text.splitlines()
    dashes = [i for i, ln in enumerate(lines) if ln.strip().startswith("-----")]
    if len(dashes) < 2:
        raise SoundingError(f"'{path}': the sounding table has no dashed borders")
    names = lines[dashes[0] + 1].split()
    rows = []
    for ln in lines[dashes[1] + 1:]:
        if not ln.strip() or not re.match(r"^\s*[\d.]", ln):
            break                       # the station block, or the next sounding
        rows.append([_cell(ln, i) for i in range(len(names))])
    data = np.array(rows, dtype=float).reshape(-1, len(names))

    def column(name: str) -> np.ndarray:
        return data[:, names.index(name)] if name in names else np.full(len(data), np.nan)

    info = dict(re.findall(r"^\s*([A-Za-z][A-Za-z ]+):\s*(\S+)\s*$", text, re.MULTILINE))
    station = info.get("Station number") or (lines[0].split()[0] if lines[0].split() else None)
    time = None
    if "Observation time" in info:
        try:
            time = datetime.strptime(info["Observation time"], "%y%m%d/%H%M").replace(
                tzinfo=timezone.utc)
        except ValueError:
            pass
    meta = dict(time=time, station=station,
                lat=_to_float(info.get("Station latitude")),
                lon=_to_float(info.get("Station longitude")),
                elevation=_to_float(info.get("Station elevation")))
    return _finish(column("PRES"), column("HGHT"), column("TEMP"), column("DWPT"),
                   column("MIXR"), path, **meta)


def _cell(line: str, i: int) -> float:
    s = line[_TEXT_COL * i:_TEXT_COL * (i + 1)].strip()
    return float(s) if s else np.nan


def _to_float(s: str | None) -> float | None:
    try:
        return float(s) if s is not None else None
    except ValueError:
        return None


def _first_finite(a: np.ndarray) -> float | None:
    a = a[np.isfinite(a)]
    return float(a[0]) if a.size else None
