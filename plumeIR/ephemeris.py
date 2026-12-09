"""
Solar position for the solar-occultation geometry.

Topocentric elevation and azimuth of the sun's centre from UTC time and site
coordinates, vectorised over time.  The algorithm is the "low accuracy" solar
theory of Meeus (1998, *Astronomical Algorithms*, 2nd ed., ch. 25) with the
terms that matter at the 0.001° level added back: nutation in longitude and
obliquity (ch. 22, the four largest terms), aberration, apparent sidereal time
(ch. 12, with the equation of the equinoxes), ΔT, and the solar parallax.

Accuracy (measured 2026-11-23): against
NREL SPA (pvlib 0.16.1), 4173 samples, five sites (0° to 78° N, 45° S) on six
days (2008-2035), sun above 1°: elevation max 0.0066°, rms 0.0020°; astropy
8.0.3 agrees with SPA to 0.0012°.  The residual is the solar longitude error
of the low-accuracy theory (planetary perturbations left out, up to
~0.007°): it acts as a date-dependent clock error of −1.7 to +0.5 s, so it
is largest where the elevation changes fastest (low latitudes); at
Geldingadalir it is ≤ 0.002°.  Airmass error ``cot(el)·δel``: ≤ 0.06% at
10-20°, 0.13% at 5-10°, 0.56% at 1-5°.  Removing it needs the VSOP87
series SPA uses; not worth it against the pointing uncertainty of a manual
tracker (0.02-0.26°).

Elevations are **true (geometric)**: no refraction.  The path model uses
the true elevation (in a ray-traced table the
bending comes from RFM's own ray; in plane-parallel the true elevation is
the better input).  :func:`refraction`, :func:`apparent_elevation` and
:func:`true_elevation` give a standard-atmosphere conversion for reporting
and checks only.

Times must be UTC: a timezone-aware ``datetime`` (any zone, converted), or
``numpy.datetime64`` values, which carry no zone and are taken as UTC.  A
naive ``datetime`` is refused, because the time zone of the acquisition
computer is exactly what the ``*DATA`` keys ``utc_offset`` and
``clock_offset_s`` exist to settle.
"""

from __future__ import annotations

from collections.abc import Iterable
from dataclasses import dataclass
from datetime import datetime, timezone

import numpy as np

__all__ = [
    "SolarPosition",
    "SunObservation",
    "VISIBLE_RANGES",
    "visible_range",
    "solar_position",
    "delta_t_seconds",
    "pointing_shift",
    "refraction",
    "apparent_elevation",
    "true_elevation",
]

#: 1σ elevation error of :func:`solar_position` [deg]: the rms against NREL
#: SPA over five sites and six days (max 0.0066°).
EPHEMERIS_SIGMA = 0.002

#: Spectral ranges over which the visible fraction of the sun is measured
#: [cm⁻¹].  MIR 1750-3000: the dimming there is
#: grey to within 0.2-2% on sets 2 and 5 (below 1750 a thermal-emission
#: floor holds dim spectra up, by 1.2-2.4×); NIR from 4000 to the end of the
#: spectrum, which dims more than the MIR (10-16% at 4000-5100 on dim
#: spectra) and is evaluated on its own.  Beyond 6000 cm⁻¹ untested.
VISIBLE_RANGES: dict[str, tuple[float, float]] = {
    "mir": (1750.0, 3000.0),
    "nir": (4000.0, np.inf),
}


def visible_range(wn_centre: float) -> str:
    """
    The visible-fraction range that applies to a fit window: ``'nir'`` for a
    window centred at or above the NIR range's start, ``'mir'`` otherwise
    (a thermal-IR window included).

    Parameters
    ----------
    wn_centre : float
        Centre of the fit window [cm⁻¹].

    Returns
    -------
    str
        A key of :data:`VISIBLE_RANGES`.
    """
    return "nir" if wn_centre >= VISIBLE_RANGES["nir"][0] else "mir"


@dataclass(frozen=True)
class SunObservation:
    """
    The sun as one solar-occultation spectrum saw it.

    Attributes
    ----------
    elevation : float
        True elevation of the effective source [deg]: the ephemeris
        elevation of the sun's centre, or the configured fixed ``elev``.
    azimuth : float
        Azimuth [deg, clockwise from north]; NaN with a fixed ``elev``.
    semidiameter : float
        Angular radius of the solar disk [deg].
    sigma_elev : float
        1σ uncertainty of ``elevation`` [deg]: ephemeris and pointing in
        quadrature.  The clock is the user's.
    sun_fraction_mir, sun_fraction_nir : float
        Sun fraction measured over the MIR and NIR ranges
        (:data:`VISIBLE_RANGES`; NaN where the spectrum does not cover the
        range, or no window uses it).
    partial, below_min : bool
        Part of the sun out of view; below ``*PREPROCESS min_sun_fraction``
        (:mod:`plumeIR.preprocess.sun_fraction`).
    """
    elevation:            float
    azimuth:              float
    semidiameter:         float
    sigma_elev:           float
    sun_fraction_mir:     float = np.nan
    sun_fraction_nir:     float = np.nan
    partial:              bool = False
    below_min:            bool = False

    def sun_fraction(self, wn_centre: float) -> float:
        """
        Sun fraction for a fit window centred at ``wn_centre`` [cm⁻¹]
        (:func:`visible_range`).
        """
        return (self.sun_fraction_nir if visible_range(wn_centre) == "nir"
                else self.sun_fraction_mir)

    @property
    def airmass(self) -> float:
        """
        Plane-parallel airmass ``1/sin(elevation)``, for reference only: the
        fits use each gas's slant table.
        """
        return float(1.0 / np.sin(np.radians(self.elevation)))

_J2000 = 2451545.0                    # Julian day of 2000-01-01 12:00 TT
_EPOCH_J2000 = np.datetime64("2000-01-01T12:00:00", "us")
_SOLAR_PARALLAX_ARCSEC = 8.794        # equatorial horizontal parallax at 1 au
_SOLAR_SEMIDIAMETER_ARCSEC = 959.63   # at 1 au (Meeus ch. 55)
_ABERRATION_ARCSEC = 20.4898          # at 1 au (Meeus ch. 25)


@dataclass(frozen=True)
class SolarPosition:
    """
    Position of the sun's centre seen from a site.

    Every field has the shape of the time input (a float for a scalar time).

    Attributes
    ----------
    elevation : np.ndarray or float
        True topocentric elevation [deg above the horizon], no refraction.
    azimuth : np.ndarray or float
        Azimuth [deg, clockwise from north].
    declination : np.ndarray or float
        Apparent geocentric declination [deg].
    distance_au : np.ndarray or float
        Earth-sun distance [au].
    semidiameter : np.ndarray or float
        Angular radius of the solar disk [deg].
    """
    elevation:    np.ndarray | float
    azimuth:      np.ndarray | float
    declination:  np.ndarray | float
    distance_au:  np.ndarray | float
    semidiameter: np.ndarray | float


def _to_datetime64_utc(times) -> np.ndarray:
    """
    Convert supported time inputs to ``datetime64[us]`` in UTC.

    Raises
    ------
    ValueError
        For a naive ``datetime``, whose time zone is unknown.
    TypeError
        For an unsupported type.
    """
    def one(t) -> np.datetime64:
        if isinstance(t, datetime):
            if t.tzinfo is None or t.utcoffset() is None:
                raise ValueError(
                    f"naive datetime {t.isoformat()} has no time zone; give a "
                    "timezone-aware datetime or numpy.datetime64 in UTC (the "
                    "acquisition computer's offset is set by *DATA utc_offset)")
            utc = t.astimezone(timezone.utc).replace(tzinfo=None)
            return np.datetime64(utc, "us")
        if isinstance(t, np.datetime64):
            return t.astype("datetime64[us]")
        raise TypeError(f"unsupported time type {type(t).__name__}")

    if isinstance(times, np.ndarray) and np.issubdtype(times.dtype, np.datetime64):
        return times.astype("datetime64[us]")
    if isinstance(times, (datetime, np.datetime64)):
        return np.asarray(one(times))
    if isinstance(times, Iterable) and not isinstance(times, (str, bytes)):
        return np.array([one(t) for t in times], dtype="datetime64[us]")
    raise TypeError(f"unsupported time type {type(times).__name__}")


def delta_t_seconds(year: np.ndarray | float) -> np.ndarray | float:
    """
    ΔT = TT − UT [s], Espenak & Meeus (2006) polynomial for 2005-2050.

    Outside 2005-2050 the same polynomial is used; its error there (tens of
    seconds within a few decades) moves the sun by < 0.001°, below the
    algorithm's own error.

    Parameters
    ----------
    year : np.ndarray or float
        Decimal year.

    Returns
    -------
    np.ndarray or float
        ΔT [s].
    """
    t = np.asarray(year, dtype=float) - 2000.0
    return 62.92 + 0.32217 * t + 0.005589 * t * t


def solar_position(
    times,
    lat: float,
    lon: float,
    delta_t: float | None = None,
) -> SolarPosition:
    """
    Topocentric position of the sun's centre.

    Parameters
    ----------
    times : datetime, numpy.datetime64, or a sequence/array of them
        Times in UTC (timezone-aware ``datetime`` of any zone, or
        ``datetime64`` taken as UTC).  Naive ``datetime`` is refused.
    lat : float
        Site latitude [deg, north positive].
    lon : float
        Site longitude [deg, east positive].
    delta_t : float, optional
        TT − UT [s]; default from :func:`delta_t_seconds`.

    Returns
    -------
    SolarPosition
        True elevation, azimuth, declination, distance and semidiameter, in
        the shape of ``times``.

    Raises
    ------
    ValueError
        If ``lat`` is outside [-90, 90] or a time is naive.
    """
    if not -90.0 <= lat <= 90.0:
        raise ValueError(f"latitude {lat} outside [-90, 90] deg")
    t64 = _to_datetime64_utc(times)
    scalar = t64.ndim == 0
    t64 = np.atleast_1d(t64)

    days_ut = (t64 - _EPOCH_J2000) / np.timedelta64(1, "D")      # JD_UT − J2000
    if delta_t is None:
        delta_t = delta_t_seconds(2000.0 + days_ut / 365.25)
    days_tt = days_ut + np.asarray(delta_t, dtype=float) / 86400.0
    T = days_tt / 36525.0                                        # Julian centuries TT
    T_ut = days_ut / 36525.0

    # Geometric mean longitude, mean anomaly, eccentricity (Meeus 25.2-25.4)
    L0 = 280.46646 + T * (36000.76983 + 0.0003032 * T)
    M = 357.52911 + T * (35999.05029 - 0.0001537 * T)
    e = 0.016708634 - T * (0.000042037 + 0.0000001267 * T)
    Mr = np.radians(M)
    C = ((1.914602 - T * (0.004817 + 0.000014 * T)) * np.sin(Mr)
         + (0.019993 - 0.000101 * T) * np.sin(2 * Mr)
         + 0.000289 * np.sin(3 * Mr))
    true_lon = L0 + C
    true_anom = np.radians(M + C)
    R = 1.000001018 * (1 - e * e) / (1 + e * np.cos(true_anom))  # au

    # Nutation, four largest terms (Meeus ch. 22) [deg]
    omega = np.radians(125.04452 - 1934.136261 * T)
    Ls = np.radians(280.4665 + 36000.7698 * T)
    Lm = np.radians(218.3165 + 481267.8813 * T)
    dpsi = (-17.20 * np.sin(omega) - 1.32 * np.sin(2 * Ls)
            - 0.23 * np.sin(2 * Lm) + 0.21 * np.sin(2 * omega)) / 3600.0
    deps = (9.20 * np.cos(omega) + 0.57 * np.cos(2 * Ls)
            + 0.10 * np.cos(2 * Lm) - 0.09 * np.cos(2 * omega)) / 3600.0
    eps0 = (23.0 + 26.0 / 60 + 21.448 / 3600
            - (46.8150 * T + 0.00059 * T**2 - 0.001813 * T**3) / 3600.0)
    eps = np.radians(eps0 + deps)

    # Apparent longitude (nutation + aberration), RA and declination
    lam = np.radians(true_lon + dpsi - _ABERRATION_ARCSEC / 3600.0 / R)
    ra = np.arctan2(np.cos(eps) * np.sin(lam), np.cos(lam))
    dec = np.arcsin(np.sin(eps) * np.sin(lam))

    # Apparent sidereal time at Greenwich (Meeus 12.4 + equation of equinoxes)
    gmst = (280.46061837 + 360.98564736629 * days_ut
            + T_ut**2 * (0.000387933 - T_ut / 38710000.0))
    gast = gmst + dpsi * np.cos(eps)
    hour_angle = np.radians(gast + lon) - ra

    phi = np.radians(lat)
    sin_h = (np.sin(phi) * np.sin(dec)
             + np.cos(phi) * np.cos(dec) * np.cos(hour_angle))
    h_geo = np.degrees(np.arcsin(np.clip(sin_h, -1.0, 1.0)))
    # Topocentric: the observer is displaced from Earth's centre by its radius
    h_topo = h_geo - _SOLAR_PARALLAX_ARCSEC / 3600.0 / R * np.cos(np.radians(h_geo))
    az = np.degrees(np.arctan2(
        np.sin(hour_angle),
        np.cos(hour_angle) * np.sin(phi) - np.tan(dec) * np.cos(phi))) + 180.0
    az = np.mod(az, 360.0)
    semi = _SOLAR_SEMIDIAMETER_ARCSEC / 3600.0 / R

    out = dict(elevation=h_topo, azimuth=az, declination=np.degrees(dec),
               distance_au=R, semidiameter=semi)
    if scalar:
        out = {k: float(v[0]) for k, v in out.items()}
    return SolarPosition(**out)


# Segment table on θ in [1e-3, π], with the θ → 0 limit (fraction 0,
# centroid at the rim) prepended: below ~1e-3 rad, 2θ − sin 2θ cancels to
# noise in double precision and the fraction stops increasing.
_THETA = np.linspace(1e-3, np.pi, 2000)
_SEGMENT_FRACTION = np.concatenate(
    ([0.0], (2.0 * _THETA - np.sin(2.0 * _THETA)) / (2.0 * np.pi)))
_SEGMENT_CENTROID = np.concatenate(
    ([1.0], 4.0 * np.sin(_THETA) ** 3 / (3.0 * (2.0 * _THETA - np.sin(2.0 * _THETA)))))


def pointing_shift(
    visible_fraction: np.ndarray | float,
    semidiameter: np.ndarray | float,
) -> np.ndarray | float:
    """
    Shift of the effective source when part of the solar disk is cut off [deg].

    The light reaching the detector comes from the visible part of the
    disk, so the path follows that part's light-weighted centre, not the
    sun's centre.  Modelled as a uniform disk cut by a straight edge (the
    field stop, much larger than the sun): a visible segment of half-angle
    θ holds ``(θ − sin θ cos θ)/π`` of the disk and its centroid lies
    ``4 r sin³θ / (3 (2θ − sin 2θ))`` from the centre.  Against a circular
    field stop of radius 0.60° (MIDAC, 21 mrad) and a 0.263° sun the shift
    agrees to within a few percent:
    0.113° at half the disk in both.

    Parameters
    ----------
    visible_fraction : np.ndarray or float
        Fraction of the disk inside the field, clipped to [0, 1].
    semidiameter : np.ndarray or float
        Angular radius of the disk [deg].

    Returns
    -------
    np.ndarray or float
        Distance of the effective source from the sun's centre [deg]: 0 for
        the whole disk, rising to the radius as the visible sliver vanishes.
    """
    f = np.clip(np.asarray(visible_fraction, dtype=float), 0.0, 1.0)
    shift = np.interp(f, _SEGMENT_FRACTION, _SEGMENT_CENTROID) * np.asarray(semidiameter)
    return float(shift) if shift.ndim == 0 else shift


def refraction(
    elevation: np.ndarray | float,
    pressure: float = 1010.0,
    temperature: float = 283.0,
    apparent: bool = False,
) -> np.ndarray | float:
    """
    Standard atmospheric refraction [deg], for reporting and checks only.

    Saemundsson (1986) from a true elevation, Bennett (1982) from an apparent
    one, both scaled by ``(P/1010)·(283/T)``.  Below −1° (sun below the
    horizon) refraction is returned as 0.  The solar path model does not use
    this: a ray-traced table takes the bending from RFM's own ray.

    Parameters
    ----------
    elevation : np.ndarray or float
        Elevation [deg], true unless ``apparent``.
    pressure : float
        Surface pressure [mbar].
    temperature : float
        Surface temperature [K].
    apparent : bool
        True if ``elevation`` is apparent (observed), False if true.

    Returns
    -------
    np.ndarray or float
        Refraction [deg], apparent minus true elevation.
    """
    h = np.asarray(elevation, dtype=float)
    with np.errstate(divide="ignore", invalid="ignore"):
        if apparent:
            r = 1.0 / np.tan(np.radians(h + 7.31 / (h + 4.4)))
        else:
            r = 1.02 / np.tan(np.radians(h + 10.3 / (h + 5.11)))
    r = np.where(h > -1.0, r / 60.0 * (pressure / 1010.0) * (283.0 / temperature), 0.0)
    return float(r) if r.ndim == 0 else r


def apparent_elevation(
    true_elev: np.ndarray | float,
    pressure: float = 1010.0,
    temperature: float = 283.0,
) -> np.ndarray | float:
    """
    Apparent elevation [deg] from a true one, standard refraction.

    Parameters
    ----------
    true_elev : np.ndarray or float
        True elevation [deg].
    pressure : float
        Surface pressure [mbar].
    temperature : float
        Surface temperature [K].

    Returns
    -------
    np.ndarray or float
        Apparent elevation [deg].
    """
    return true_elev + refraction(true_elev, pressure, temperature, apparent=False)


def true_elevation(
    apparent_elev: np.ndarray | float,
    pressure: float = 1010.0,
    temperature: float = 283.0,
) -> np.ndarray | float:
    """
    True elevation [deg] from an apparent one, standard refraction.

    Parameters
    ----------
    apparent_elev : np.ndarray or float
        Apparent elevation [deg].
    pressure : float
        Surface pressure [mbar].
    temperature : float
        Surface temperature [K].

    Returns
    -------
    np.ndarray or float
        True elevation [deg].
    """
    return apparent_elev - refraction(apparent_elev, pressure, temperature, apparent=True)
