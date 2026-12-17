"""
Measurements of the air at the observer: ``*GEOMETRY obs_temp``,
``obs_pres``, ``obs_rh`` and ``obs_log`` (3.0.0rc9, 2026-12-16).

What a user measures at the instrument, at the time of measurement, is ground
truth: every geometry accepts it and uses what applies.

========  ==========================================================
layer     temperature and pressure of the ambient path (the parameter
          ``atm_temp`` and the gas tables' pressure ``atm_pres``, internal
          names kept); humidity the ambient H2O reference column and the
          H2O background of the ratio panels
emission  the profile moved to the observer (:mod:`plumeIR.atmosphere`)
solar     the same, and the pressure the Xgas dry-air column
========  ==========================================================

**A single value per quantity, or a log.**  ``obs_log`` names a CSV with a
``time`` column and any of ``temp`` [K], ``pres`` [hPa], ``rh`` [%], for
readings that change over a series (as clear sky and blackbodies already
do).  A quantity comes from one of the two, never both.  The log's times are
written in the spectra's clock, the clock the instrument's files write theirs
in, so the same ``*DATA utc_offset`` and ``clock_offset_s`` apply to both, and
the log is matched to each spectrum's recorded time (mid-acquisition where the
duration is known).  Values are interpolated linearly to each spectrum (a
dense measured log, unlike the fitted drift polynomial); a spectrum outside
the log's span is an error, never extrapolated.

Everything built once per series (the layer gas tables, the emission and
solar profile, atmosphere and slant tables) is built from the log's median.
Per spectrum:

- layer: ``atm_temp`` held at (or fitted from) the logged temperature;
- emission: ``dt_prox`` the logged temperature minus the median, and the
  ``H2O_sc`` start the logged H2O over the median's;
- solar: the Xgas dry-air column at the logged pressure.

Holding the pressure at the median costs ~0.5% in line width over ±5 hPa.
"""

from __future__ import annotations

import hashlib
import logging
from dataclasses import dataclass, replace
from functools import lru_cache
from pathlib import Path
from typing import Sequence

import numpy as np

from plumeIR.exceptions import ConfigError, PlumeIRError

logger = logging.getLogger(__name__)

#: Quantities an observer measures, in the order they are listed.
QUANTITIES: tuple[str, ...] = ("temp", "pres", "rh")
#: The config key of each quantity's single value.
KEY_OF: dict[str, str] = {"temp": "obs_temp", "pres": "obs_pres", "rh": "obs_rh"}
#: Units, as the keys and the log's columns take them.
UNITS: dict[str, str] = {"temp": "K", "pres": "hPa", "rh": "%"}
#: Limits a logged value must respect (those of the keys).
_LIMITS: dict[str, tuple[float, float]] = {"temp": (0.0, np.inf), "pres": (0.0, np.inf),
                                           "rh": (0.0, 100.0)}
#: Column of the log's times.
TIME_COLUMN = "time"

#: ``summary.txt`` warns when the median opaque-band brightness temperature
#: (emission, the air within metres of the instrument) differs from the
#: thermometer by more than this [K].
OPAQUE_BT_WARN_K = 2.0


class ObserverError(PlumeIRError):
    """An observer log that cannot be used for the spectra given."""


# =============================================================================
# The log
# =============================================================================

@dataclass(frozen=True)
class ObserverLog:
    """
    Readings at the observer over time (``*GEOMETRY obs_log``).

    Attributes
    ----------
    path : Path
        The CSV file.
    sha256 : str
        Its SHA-256, for ``summary.txt``.
    times : np.ndarray
        ``datetime64[ns]``, shape (n,), increasing: the times as written, in
        the spectra's clock.
    values : dict
        Quantity (``'temp'``, ``'pres'``, ``'rh'``) → values, shape (n,), NaN
        where a row leaves the quantity blank.  Only the quantities the log
        has.
    """
    path:   Path
    sha256: str
    times:  np.ndarray
    values: dict

    @property
    def quantities(self) -> tuple[str, ...]:
        """The quantities the log has, in :data:`QUANTITIES` order."""
        return tuple(q for q in QUANTITIES if q in self.values)

    def median(self, quantity: str) -> float:
        """Median of a quantity over the log's rows."""
        return float(np.nanmedian(self.values[quantity]))

    def at(self, quantity: str, times: np.ndarray) -> np.ndarray:
        """
        A quantity interpolated linearly to ``times``.

        Parameters
        ----------
        quantity : str
            One of :attr:`quantities`.
        times : np.ndarray
            ``datetime64``, in the spectra's clock.

        Returns
        -------
        np.ndarray
            Shape of ``times``.

        Raises
        ------
        ObserverError
            If a time lies outside the span of the quantity's readings.
        """
        ok = np.isfinite(self.values[quantity])
        t_log = self.times[ok].astype("datetime64[ns]").astype(np.int64)
        t = np.asarray(times).astype("datetime64[ns]").astype(np.int64)
        outside = (t < t_log[0]) | (t > t_log[-1])
        if outside.any():
            first = np.asarray(times)[outside][0]
            raise ObserverError(
                f"obs_log {self.path.name}: {int(outside.sum())} spectra lie outside "
                f"the span of its {quantity} readings "
                f"({_iso(self.times[ok][0])} to {_iso(self.times[ok][-1])}), e.g. "
                f"{_iso(first)}; a log is not extrapolated. Extend the log, or "
                f"check that its times are written in the spectra's clock")
        return np.interp(t.astype(float), t_log.astype(float),
                         self.values[quantity][ok])


def _iso(t: np.datetime64) -> str:
    return str(np.datetime_as_string(np.datetime64(t, "s")))


def read_observer_log(path: str | Path) -> ObserverLog:
    """
    Read an observer log.

    Parameters
    ----------
    path : str or Path
        CSV with a header line: ``time`` (ISO 8601 or any format pandas
        reads, without a time zone: the spectra's clock) and any of ``temp``
        [K], ``pres`` [hPa], ``rh`` [%] (names case-blind).  Blank cells are
        allowed; other columns are ignored with a warning.

    Returns
    -------
    ObserverLog

    Raises
    ------
    ConfigError
        If the file cannot be read, has no ``time`` column or no quantity,
        times that do not parse, carry a time zone or repeat, a quantity with
        fewer than two readings, or a value outside the quantity's limits.
    """
    path = Path(path)
    return _read(str(path.resolve()), *_stamp(path))


def _stamp(path: Path) -> tuple[int, int]:
    try:
        st = path.stat()
    except OSError as exc:
        raise ConfigError(f"GEOMETRY.obs_log: cannot read {path}: {exc}") from exc
    return st.st_mtime_ns, st.st_size


@lru_cache(maxsize=8)
def _read(path: str, _mtime: int, _size: int) -> ObserverLog:
    import pandas as pd

    where = f"GEOMETRY.obs_log ({Path(path).name})"
    data = Path(path).read_bytes()
    try:
        from io import BytesIO
        table = pd.read_csv(BytesIO(data), skipinitialspace=True)
    except (ValueError, pd.errors.ParserError) as exc:
        raise ConfigError(f"{where}: not a readable CSV: {exc}") from exc
    table.columns = [str(c).strip().lower() for c in table.columns]
    if TIME_COLUMN not in table:
        raise ConfigError(f"{where}: no '{TIME_COLUMN}' column (columns: "
                          f"{list(table.columns)})")
    found = [q for q in QUANTITIES if q in table]
    if not found:
        raise ConfigError(f"{where}: none of the columns {list(QUANTITIES)} "
                          f"({', '.join(f'{q} [{UNITS[q]}]' for q in QUANTITIES)})")
    other = [c for c in table.columns if c != TIME_COLUMN and c not in QUANTITIES]
    if other:
        logger.warning("%s: columns %s ignored", where, other)
    try:
        times = pd.to_datetime(table[TIME_COLUMN].astype(str).str.strip())
    except (ValueError, TypeError) as exc:
        raise ConfigError(f"{where}: times that do not parse: {exc}") from exc
    if getattr(times.dt, "tz", None) is not None:
        raise ConfigError(f"{where}: times carry a time zone; write them in the "
                          f"spectra's clock, without a zone (utc_offset and "
                          f"clock_offset_s apply to both)")
    order = np.argsort(times.to_numpy(), kind="stable")
    t = times.to_numpy()[order].astype("datetime64[ns]")
    if np.any(np.diff(t.astype(np.int64)) == 0):
        raise ConfigError(f"{where}: repeated times")
    values = {}
    for q in found:
        v = pd.to_numeric(table[q], errors="coerce").to_numpy(float)[order]
        bad = table[q].notna().to_numpy()[order] & ~np.isfinite(v)
        if bad.any():
            raise ConfigError(f"{where}: {int(bad.sum())} {q} values that are not numbers")
        n = int(np.isfinite(v).sum())
        if n < 2:
            raise ConfigError(f"{where}: {q} has {n} reading(s); a log needs two "
                              f"or more (a single value is obs_{q})")
        lo, hi = _LIMITS[q]
        out = np.isfinite(v) & ((v <= lo) | (v > hi))
        if out.any():
            raise ConfigError(f"{where}: {q} values outside ({lo:g}, {hi:g}] "
                              f"{UNITS[q]}, e.g. {v[out][0]:g}")
        values[q] = v
    return ObserverLog(path=Path(path), sha256=hashlib.sha256(data).hexdigest(),
                       times=t, values=values)


# =============================================================================
# The values a series is built from
# =============================================================================

def resolve_observer(single: dict, log_path: str | Path | None, *,
                     check_files: bool = True) -> tuple[dict, tuple[str, ...]]:
    """
    The value of each quantity a series is built from: the single value, or
    the log's median.

    Parameters
    ----------
    single : dict
        Quantity → the ``obs_*`` key's value (None when not set).
    log_path : str, Path or None
        ``obs_log``.
    check_files : bool
        False when a finished series' config is reopened: a log that cannot
        be read then gives NaN for its quantities, with a warning, instead of
        an error.

    Returns
    -------
    values : dict
        Quantity → value (None when neither gives it).
    logged : tuple of str
        The quantities that come from the log.

    Raises
    ------
    ConfigError
        If a quantity is given both ways, or the log cannot be read.
    """
    values = {q: (None if single.get(q) is None else float(single[q])) for q in QUANTITIES}
    if log_path is None:
        return values, ()
    try:
        log = read_observer_log(log_path)
    except ConfigError:
        if check_files:
            raise
        logger.warning("GEOMETRY.obs_log %s cannot be read; its quantities are NaN "
                       "here (nothing is refitted)", log_path)
        return values, ()
    both = [q for q in log.quantities if values[q] is not None]
    if both:
        raise ConfigError(
            "GEOMETRY: " + ", ".join(KEY_OF[q] for q in both)
            + f" given both as a single value and in obs_log ({Path(log_path).name}); "
            "a quantity comes from one or the other")
    for q in log.quantities:
        values[q] = log.median(q)
    logger.info("Observer log %s: %d readings; medians %s", Path(log_path).name,
                log.times.size, ", ".join(f"{q} {values[q]:.4g} {UNITS[q]}"
                                          for q in log.quantities))
    return values, log.quantities


def built_values(geometry) -> dict:
    """
    The observer values a geometry was built from (single or log median).

    Layer: ``atm_temp``, ``atm_pres`` and ``obs_rh``; emission and solar:
    ``obs_temp``, ``obs_pres``, ``obs_rh``.  None where not given.
    """
    from plumeIR.config.objects import LayerGeometry
    if isinstance(geometry, LayerGeometry):
        return {"temp": geometry.atm_temp, "pres": geometry.atm_pres,
                "rh": geometry.obs_rh}
    return {q: getattr(geometry, KEY_OF[q], None) for q in QUANTITIES}


# =============================================================================
# Per spectrum
# =============================================================================

@dataclass(frozen=True)
class ObserverReading:
    """
    The air at the observer when one spectrum was measured.

    Attributes
    ----------
    temp, pres, rh : float or None
        [K], [hPa], [%]; None where not measured.
    logged : tuple of str
        The quantities read from ``obs_log`` at this spectrum's time (the
        rest are the single values, the same for every spectrum).
    """
    temp:   float | None = None
    pres:   float | None = None
    rh:     float | None = None
    logged: tuple[str, ...] = ()

    def value(self, quantity: str) -> float | None:
        """The value of one quantity."""
        return getattr(self, quantity)


def recorded_times(spectra: Sequence) -> np.ndarray:
    """
    Each spectrum's time in its own clock (the files' times), at
    mid-acquisition where the duration is recorded: what a log in the
    spectra's clock is matched to.

    Raises
    ------
    ObserverError
        If a spectrum has no time.
    """
    out = []
    for s in spectra:
        if s.timestamp is None:
            raise ObserverError(f"obs_log needs every spectrum's time; {s.filename} "
                                f"has none")
        t = np.datetime64(s.timestamp.replace(tzinfo=None), "ns")
        if s.duration_s is not None:
            t = t + np.timedelta64(int(round(0.5e9 * s.duration_s)), "ns")
        out.append(t)
    return np.array(out, dtype="datetime64[ns]")


def observe(spectra: Sequence, geometry) -> list:
    """
    Attach each spectrum's :class:`ObserverReading` (``Spectrum.observer``).

    Parameters
    ----------
    spectra : sequence of Spectrum
    geometry
        Built by :func:`plumeIR.config.builder.build_geometry`: its observer
        values (:func:`built_values`) and ``obs_log``.

    Returns
    -------
    list of Spectrum
        New spectra; unchanged (the inputs) when nothing is measured.

    Raises
    ------
    ObserverError
        If a spectrum has no time, or lies outside the log's span.
    """
    values = built_values(geometry)
    log_path = getattr(geometry, "obs_log", None)
    log = read_observer_log(log_path) if log_path is not None else None
    if log is None and all(v is None for v in values.values()):
        return list(spectra)
    logged = log.quantities if log is not None else ()
    per = {}
    if logged:
        times = recorded_times(spectra)
        per = {q: log.at(q, times) for q in logged}
    out = []
    for i, s in enumerate(spectra):
        reading = {q: (float(per[q][i]) if q in per else values[q]) for q in QUANTITIES}
        out.append(replace(s, observer=ObserverReading(**reading, logged=logged)))
    return out


def readings_table(spectra: Sequence) -> dict:
    """
    The observer columns of the wide results table, per spectrum.

    Returns
    -------
    dict
        ``obs_temp`` / ``obs_pres`` / ``obs_rh`` → list of values, one per
        spectrum (only the quantities measured); empty when none is.
    """
    readings = [getattr(s, "observer", None) for s in spectra]
    if all(r is None for r in readings):
        return {}
    cols = {}
    for q in QUANTITIES:
        vals = [np.nan if r is None or r.value(q) is None else r.value(q) for r in readings]
        if np.isfinite(vals).any():
            cols[KEY_OF[q]] = vals
    return cols


def vmr_ratio(reading: ObserverReading, base: dict) -> float | None:
    """
    H2O volume mixing ratio at a reading over that at the built values, or
    None when no humidity is logged.

    The temperature and pressure are the reading's (logged or single); the
    saturation pressure is :func:`plumeIR.units.saturation_pressure`.
    """
    if "rh" not in reading.logged or base.get("rh") is None:
        return None
    from plumeIR.units import rh_to_vmr
    t0, p0 = base.get("temp"), base.get("pres")
    t = reading.temp if reading.temp is not None else t0
    p = reading.pres if reading.pres is not None else p0
    if t is None or p is None or t0 is None or p0 is None:
        # Without a temperature and pressure the relative humidity alone.
        return float(reading.rh / base["rh"])
    return float(rh_to_vmr(reading.rh, pres=p, temp=t) / rh_to_vmr(base["rh"], pres=p0, temp=t0))


# =============================================================================
# Summary
# =============================================================================

def summary_lines(geometry, spectra: Sequence, preprocess_table=None) -> list[str]:
    """
    The observer block of ``summary.txt``.

    The source of each quantity (the single value, or the log with its
    SHA-256), the log's median and its spread over the spectra fitted, and,
    for emission, the opaque-band brightness temperature against the
    thermometer (warning above :data:`OPAQUE_BT_WARN_K`).

    Parameters
    ----------
    geometry
        The series' geometry.
    spectra : sequence of Spectrum
        As fitted, with ``observer`` set.
    preprocess_table : pandas.DataFrame or None
        The preprocessing table (``env_bt_opaque`` per ``spectrum_id``).

    Returns
    -------
    list of str
        The site (``lat``, ``lon``, ``obs_height`` where given) first; empty
        when nothing is given.
    """
    values = built_values(geometry)
    log_path = getattr(geometry, "obs_log", None)
    site = [f"{name} {getattr(geometry, name):g}{unit}"
            for name, unit in (("lat", ""), ("lon", ""), ("obs_height", " km"))
            if getattr(geometry, name, None) is not None]
    lines = [f"site            {', '.join(site)}"] if site else []
    if log_path is None and all(v is None for v in values.values()):
        return lines
    singles = [f"{KEY_OF[q]} {values[q]:g} {UNITS[q]}" for q in QUANTITIES
               if values[q] is not None]
    readings = [getattr(s, "observer", None) for s in spectra]
    logged = next((r.logged for r in readings if r is not None), ())
    if log_path is not None:
        try:
            log = read_observer_log(log_path)
            lines.append(f"observer log    {log_path} (sha256 {log.sha256[:16]}), "
                         f"{log.times.size} readings, {_iso(log.times[0])} to "
                         f"{_iso(log.times[-1])}")
        except ConfigError:
            lines.append(f"observer log    {log_path} (not readable)")
        for q in logged:
            v = np.array([r.value(q) for r in readings if r is not None], float)
            if v.size:
                lines.append(f"                {KEY_OF[q]} median {values[q]:.4g} {UNITS[q]} "
                             f"(log), over the spectra {np.min(v):.4g}-{np.max(v):.4g}")
        singles = [f"{KEY_OF[q]} {values[q]:g} {UNITS[q]}" for q in QUANTITIES
                   if values[q] is not None and q not in logged]
    if singles:
        lines.append(f"observer        {', '.join(singles)}")
    lines += opaque_bt_lines(spectra, preprocess_table)
    return lines


def opaque_bt_lines(spectra: Sequence, preprocess_table) -> list[str]:
    """
    Emission: the median opaque-band brightness temperature against the
    thermometer, per spectrum; a warning above :data:`OPAQUE_BT_WARN_K`.

    Both measure the air at the instrument (the brightness temperature the
    air within metres of it), so a difference points to a sunlit or
    misplaced thermometer, or to a calibration offset.
    """
    if preprocess_table is None or "env_bt_opaque" not in preprocess_table:
        return []
    from plumeIR.retrieval.run import spectrum_id
    temps = {spectrum_id(s): s.observer.temp for s in spectra
             if getattr(s, "observer", None) is not None and s.observer.temp is not None}
    if not temps:
        return []
    table = preprocess_table.set_index("spectrum_id")["env_bt_opaque"]
    diff = np.array([table.get(sid, np.nan) - t for sid, t in temps.items()], float)
    diff = diff[np.isfinite(diff)]
    if not diff.size:
        return []
    med = float(np.median(diff))
    line = (f"                opaque-band brightness temperature minus obs_temp: median "
            f"{med:+.2f} K [{np.percentile(diff, 5):+.2f}, {np.percentile(diff, 95):+.2f}]")
    if abs(med) > OPAQUE_BT_WARN_K:
        logger.warning("The opaque-band brightness temperature differs from obs_temp by "
                       "%+.2f K (median): a sunlit or misplaced thermometer, or a "
                       "calibration offset", med)
        line += f"  WARNING: more than {OPAQUE_BT_WARN_K:g} K"
    return [line]
