"""
Atmosphere profiles for RFM: a climatology merged with a sounding and moved
to the measurements at the observer, with hydrostatic heights.

A profile is the dict of :func:`rfmwrapper.readAtm`: ``HGT`` [km], ``PRE``
[hPa], ``TEM`` [K] and one entry per gas [ppmv], levels from the bottom up.

**Heights are rebuilt from pressure, always.**  Sounding heights are
geopotential, a climatology's heights belong to its own temperatures, and
the slant tables integrate number density along a ray in geometric height
(section 4.1), so the column of the built profile is right only if its
(z, p, T) are hydrostatic.  :func:`hypsometric_heights` integrates
``dz = (R T_v / (M_dry g)) d ln p`` with the virtual temperature and normal
gravity at the site latitude (Somigliana, inverse-square in height), the
layer-mean ``T_v`` taken as the logarithmic mean (exact for T linear in z).
Rebuilding the FASCOD profiles from their own surface reproduces their
heights to 1-31 m up to 50 km.

Two steps, the second applied to whatever the first gives (a merged
sounding, or the climatology alone):

:func:`merge_sounding`
    Sounding temperature on the sounding's levels (thinned to a minimum
    spacing) up to its top; sounding H2O up to its tropopause, since
    radiosonde humidity above it is not usable (a dew point near -80 °C at
    8 hPa reads 130-220 ppmv where the stratosphere holds ~5).  Above each,
    the climatology, with the offset at the join (temperature difference,
    log H2O ratio) tapering linearly to zero over ``blend_km``.  Other gases
    from the climatology, interpolated in ln p.
:func:`adjust_to_observer`
    The profile moved to the measurements at the observer (``*GEOMETRY
    obs_temp``, ``obs_pres``, ``obs_rh``; DEFER-31, 2026-12-16), each offset
    taken against the profile at ``obs_height`` (never a station's surface
    value): pressures scaled to ``pres`` over the whole column; H2O scaled to
    the relative humidity ``rh``, tapering linearly to no change
    ``boundary_km`` above the observer; a temperature offset tapering
    linearly to zero ``boundary_km`` above the observer over a sounding (the
    sounding measured the air aloft, and the gap at the ground is the
    boundary layer: time of day, station distance and height), or at the
    tropopause over the climatology alone (which knows nothing of the day).
    ``boundary_km`` is counted from the observer, not from sea level: an
    Etna summit observer at 3.4 km tapers to 5.4 km.  An entry far from the
    profile is applied, with a warning (:data:`TEMP_WARN_K`,
    :data:`PRES_WARN_HPA`).
"""

from __future__ import annotations

import hashlib
import logging
from pathlib import Path

import numpy as np

from plumeIR.atmosphere.sounding import Sounding, SoundingError, saturation_vapour_pressure

logger = logging.getLogger(__name__)

R_GAS = 8.314462618            # J mol⁻¹ K⁻¹
M_DRY = 28.964e-3              # kg mol⁻¹ (RFM WGTAIR)
M_H2O = 18.015e-3              # kg mol⁻¹
G0 = 9.80665                   # m s⁻², standard gravity (geopotential metre)
R_EARTH = 6371.0e3             # m

#: Default minimum spacing between sounding levels kept [km].
MIN_SPACING_KM = 0.05
#: Default depth over which an offset at a join tapers to zero [km].
BLEND_KM = 2.0
#: Depth above the observer over which the humidity offset, and over a
#: sounding the temperature offset, tapers to none [km].
BOUNDARY_KM = 2.0
#: An observer temperature this far from the profile at ``obs_height`` is
#: warned of [K] (a sunlit summit thermometer reads warm).  Applied either way.
TEMP_WARN_K = 5.0
#: An observer pressure this far from the profile at ``obs_height`` is warned
#: of [hPa]: after the hydrostatic rebuild that points to a wrong
#: ``obs_height`` or barometer.  Applied either way.
PRES_WARN_HPA = 5.0
#: How the temperature offset tapers: over a sounding, or the climatology.
TEMP_TAPERS = ("boundary", "tropopause")
#: Lapse rate used to extend a profile down to the observer [K/km].
EXTEND_LAPSE = 6.5


# =============================================================================
# Hydrostatics
# =============================================================================

def normal_gravity(lat: float, z_m: np.ndarray | float) -> np.ndarray:
    """
    Normal gravity at latitude and geometric height.

    Parameters
    ----------
    lat : float
        Latitude [degrees].
    z_m : np.ndarray or float
        Geometric height above sea level [m].

    Returns
    -------
    np.ndarray
        Gravity [m s⁻²]: Somigliana's WGS84 surface value scaled by the
        inverse square of the distance from the Earth's centre.
    """
    s2 = np.sin(np.radians(lat)) ** 2
    g_sfc = 9.7803253359 * (1 + 0.00193185265241 * s2) / np.sqrt(1 - 0.00669437999013 * s2)
    return g_sfc * (R_EARTH / (R_EARTH + np.asarray(z_m, dtype=float))) ** 2


def geometric_height(h_gp_m: np.ndarray | float, lat: float) -> np.ndarray:
    """
    Geometric height from geopotential height.

    Parameters
    ----------
    h_gp_m : np.ndarray or float
        Geopotential height [m] (geopotential / g0).
    lat : float
        Latitude [degrees].

    Returns
    -------
    np.ndarray
        Geometric height [m], from ``g0·h = g_s R z / (R + z)`` with the
        inverse-square gravity of :func:`normal_gravity`.
    """
    g_s = float(normal_gravity(lat, 0.0))
    x = G0 * np.asarray(h_gp_m, dtype=float) / g_s
    return R_EARTH * x / (R_EARTH - x)


def virtual_temperature(temp: np.ndarray, h2o_ppmv: np.ndarray) -> np.ndarray:
    """
    Virtual temperature of moist air.

    Parameters
    ----------
    temp : np.ndarray
        Temperature [K].
    h2o_ppmv : np.ndarray
        H2O volume mixing ratio [ppmv].

    Returns
    -------
    np.ndarray
        [K]: the temperature dry air would need for the same density.
    """
    x = np.asarray(h2o_ppmv, dtype=float) * 1e-6
    return np.asarray(temp, dtype=float) / (1.0 - x * (1.0 - M_H2O / M_DRY))


def hypsometric_heights(pres: np.ndarray, temp: np.ndarray, h2o_ppmv: np.ndarray,
                        lat: float, anchor: int, z_anchor_km: float) -> np.ndarray:
    """
    Geometric heights of pressure levels from hydrostatic balance.

    Parameters
    ----------
    pres : np.ndarray
        Pressure [hPa], strictly decreasing, shape (n,).
    temp : np.ndarray
        Temperature [K], shape (n,).
    h2o_ppmv : np.ndarray
        H2O [ppmv], shape (n,).
    lat : float
        Latitude [degrees], for gravity.
    anchor : int
        Index of the level whose height is known.
    z_anchor_km : float
        Its geometric height [km].

    Returns
    -------
    np.ndarray
        Heights [km], shape (n,), integrated up and down from the anchor.
    """
    p = np.asarray(pres, dtype=float)
    if np.any(np.diff(p) >= 0):
        raise ValueError("hypsometric_heights: pressure must decrease strictly")
    tv = virtual_temperature(temp, h2o_ppmv)
    # Logarithmic mean of T_v per layer (exact for T linear in z).
    t1, t2 = tv[:-1], tv[1:]
    with np.errstate(divide="ignore", invalid="ignore"):
        tm = np.where(np.isclose(t1, t2), 0.5 * (t1 + t2), (t2 - t1) / np.log(t2 / t1))
    dlnp = np.log(p[:-1] / p[1:])                        # > 0, layer i -> i+1
    z = np.empty_like(p)
    z[anchor] = z_anchor_km * 1e3

    def thickness(i: int, z_from: float, upward: bool) -> float:
        dz = R_GAS * tm[i] / (M_DRY * G0) * dlnp[i]
        for _ in range(3):        # gravity at the layer midpoint
            g = float(normal_gravity(lat, z_from + (0.5 if upward else -0.5) * dz))
            dz = R_GAS * tm[i] / (M_DRY * g) * dlnp[i]
        return dz

    for i in range(anchor, p.size - 1):
        z[i + 1] = z[i] + thickness(i, z[i], True)
    for i in range(anchor - 1, -1, -1):
        z[i] = z[i + 1] - thickness(i, z[i + 1], False)
    return z / 1e3


def tropopause_height(z_km: np.ndarray, temp: np.ndarray,
                      z_min_km: float = 5.0) -> float:
    """
    Thermal tropopause (WMO): the lowest level above ``z_min_km`` at which
    the lapse rate falls to 2 K/km or less and stays so, on average, over the
    next 2 km.

    Parameters
    ----------
    z_km : np.ndarray
        Heights [km], increasing.
    temp : np.ndarray
        Temperature [K].
    z_min_km : float
        Levels below are not considered (inversions near the ground).

    Returns
    -------
    float
        [km]; the top of the profile if no level qualifies.
    """
    z = np.asarray(z_km, dtype=float)
    t = np.asarray(temp, dtype=float)
    lapse = -np.diff(t) / np.diff(z)                    # K/km, per layer
    for i in range(lapse.size):
        if z[i] < z_min_km or lapse[i] > 2.0:
            continue
        above = (z > z[i]) & (z <= z[i] + 2.0)
        if not above.any():
            return float(z[i])
        j = np.flatnonzero(above)[-1]
        if (t[i] - t[j]) / (z[j] - z[i]) <= 2.0:
            return float(z[i])
    return float(z[-1])


# =============================================================================
# Builders
# =============================================================================

def _gases(atm: dict) -> list[str]:
    return [k for k in atm if k not in ("header", "HGT", "PRE", "TEM")]


def _interp_lnp(p_new: np.ndarray, p: np.ndarray, y: np.ndarray, log: bool = False) -> np.ndarray:
    """Interpolate y(p) linearly in ln p (in ln y with ``log``); ends held."""
    x, xn = -np.log(p), -np.log(p_new)
    if log:
        return np.exp(np.interp(xn, x, np.log(np.maximum(y, 1e-30))))
    return np.interp(xn, x, y)


def _thin(z: np.ndarray, min_spacing: float) -> np.ndarray:
    """Indices of levels kept at least ``min_spacing`` apart, from the bottom."""
    keep = [0]
    for i in range(1, z.size):
        if z[i] - z[keep[-1]] >= min_spacing:
            keep.append(i)
    if keep[-1] != z.size - 1:
        keep[-1] = z.size - 1              # the top always stays
    return np.array(keep)


def _taper(z: np.ndarray, z0: float, depth: float) -> np.ndarray:
    """1 at and below z0, falling linearly to 0 at z0 + depth."""
    if depth <= 0:
        return (z <= z0).astype(float)
    return np.clip(1.0 - (z - z0) / depth, 0.0, 1.0)


def _fill_h2o(pres: np.ndarray, h2o: np.ndarray) -> np.ndarray:
    """Fill missing H2O by ln-ln interpolation between reported levels."""
    ok = np.isfinite(h2o) & (h2o > 0)
    if ok.all():
        return h2o
    if ok.sum() < 2:
        raise SoundingError("The sounding reports humidity at fewer than two levels")
    return _interp_lnp(pres, pres[ok], h2o[ok], log=True)


def sounding_heights(snd: Sounding, lat: float, clim: dict) -> np.ndarray:
    """
    Geometric heights of a sounding's levels [km], rebuilt hydrostatically.

    The thicknesses come from hydrostatic balance; the anchor is the median
    offset to the reported heights (geopotential, converted to geometric) at
    or below 100 hPa, or at every reported level if none is that low, else
    the station elevation on the lowest level.  Not the lowest level alone:
    pressures are reported to 1 hPa, which over the few hPa between the
    first levels misplaces them by ~10 m.  Measured on 25 Trapani soundings:
    rebuilt minus reported is a constant
    2-15 m per sounding with the lowest level as anchor, ±5 m (5-95%) about
    the median offset.  Missing humidity takes the climatology's for the
    virtual temperature.

    Parameters
    ----------
    snd : Sounding
    lat : float
        Latitude [degrees].
    clim : dict
        Climatology profile, for humidity gaps.

    Returns
    -------
    np.ndarray
        Heights [km], shape (snd.n_levels,).

    Raises
    ------
    SoundingError
        If no level reports a height and the station elevation is unknown.
    """
    h2o = np.where(np.isfinite(snd.h2o), snd.h2o,
                   _interp_lnp(snd.pres, np.asarray(clim["PRE"], float),
                               np.asarray(clim["H2O"], float), log=True))
    z = hypsometric_heights(snd.pres, snd.temp, h2o, lat, 0, 0.0)
    known = np.isfinite(snd.hgt_gp)
    if known.any():
        use = known & (snd.pres >= 100.0) if (known & (snd.pres >= 100.0)).any() else known
        reported = geometric_height(snd.hgt_gp[use], lat) / 1e3
        return z + float(np.median(reported - z[use]))
    if snd.elevation is not None:
        return z + snd.elevation / 1e3
    raise SoundingError(
        f"Sounding {snd.source}: no level has a height and the station "
        f"elevation is not given, so the heights cannot be anchored")


def merge_sounding(clim: dict, snd: Sounding, lat: float, *,
                   blend_km: float = BLEND_KM,
                   min_spacing_km: float = MIN_SPACING_KM) -> tuple[dict, dict]:
    """
    Merge a sounding into a climatology.

    Parameters
    ----------
    clim : dict
        Climatology profile (:func:`rfmwrapper.readAtm`), reaching above the
        sounding.
    snd : Sounding
    lat : float
        Site latitude [degrees].
    blend_km : float
        Depth over which the offsets at the sounding top (temperature) and
        tropopause (H2O) taper to zero.
    min_spacing_km : float
        Minimum spacing of the sounding levels kept.

    Returns
    -------
    atm : dict
        The merged profile, heights rebuilt hydrostatically.
    info : dict
        ``p_top`` [hPa], ``z_top`` [km], ``z_h2o_top`` [km] (top of the
        sounding humidity used), ``dT_top`` [K], ``h2o_ratio_top``,
        ``n_sounding`` (levels kept).
    """
    p_c = np.asarray(clim["PRE"], float)
    z_c = np.asarray(clim["HGT"], float)
    t_c = np.asarray(clim["TEM"], float)
    h_c = np.asarray(clim["H2O"], float)
    if snd.pres[-1] <= p_c[-1]:
        raise SoundingError("The sounding reaches above the climatology's top")

    z_s = sounding_heights(snd, lat, clim)
    keep = _thin(z_s, min_spacing_km)
    p_s, t_s, z_s = snd.pres[keep], snd.temp[keep], z_s[keep]
    h_s = _fill_h2o(snd.pres, snd.h2o)[keep]

    # H2O from the sounding only up to its tropopause.
    z_trop = tropopause_height(z_s, t_s)
    h2o_top = int(np.flatnonzero(z_s <= z_trop)[-1])
    ratio_top = h_s[h2o_top] / float(_interp_lnp(p_s[h2o_top:h2o_top + 1], p_c, h_c, log=True)[0])

    # Climatology above the sounding top, offset tapering over blend_km.
    p_top, z_top = p_s[-1], z_s[-1]
    z_c_top = float(_interp_lnp(np.array([p_top]), p_c, z_c)[0])
    dT = t_s[-1] - float(_interp_lnp(np.array([p_top]), p_c, t_c)[0])
    upper = (p_c < p_top) & (z_c >= z_c_top + min_spacing_km)
    w_up = _taper(z_c[upper], z_c_top, blend_km)

    pres = np.concatenate([p_s, p_c[upper]])
    temp = np.concatenate([t_s, t_c[upper] + w_up * dT])

    # H2O: the sounding to its tropopause, then the climatology times the
    # ratio there, tapering in ln over blend_km (in the climatology's heights).
    h_clim_all = _interp_lnp(pres, p_c, h_c, log=True)
    z_clim_all = _interp_lnp(pres, p_c, z_c)
    z_c_trop = z_clim_all[h2o_top]
    w_h = _taper(z_clim_all, z_c_trop, blend_km)
    h2o = h_clim_all * np.exp(w_h * np.log(ratio_top))
    h2o[:h2o_top + 1] = h_s[:h2o_top + 1]

    atm = {"HGT": None, "PRE": pres, "TEM": temp, "H2O": h2o}
    for gas in _gases(clim):
        if gas != "H2O":
            atm[gas] = _interp_lnp(pres, p_c, np.asarray(clim[gas], float), log=True)
    atm["HGT"] = hypsometric_heights(pres, temp, h2o, lat, 0, z_s[0])
    info = {"p_top": float(p_top), "z_top": float(z_top),
            "z_h2o_top": float(z_s[h2o_top]), "dT_top": float(dT),
            "h2o_ratio_top": float(ratio_top), "n_sounding": int(keep.size)}
    logger.info(
        "Profile: %d sounding levels to %.1f km (%.0f hPa), temperature "
        "offset to the climatology %+.1f K there; sounding H2O to %.1f km "
        "(x%.2f the climatology)", keep.size, z_top, p_top, dT,
        z_s[h2o_top], ratio_top)
    return _ordered(atm, clim), info


def adjust_to_observer(atm: dict, obs_height: float, lat: float, *,
                       temp: float | None = None, rh: float | None = None,
                       pres: float | None = None, temp_taper: str = "tropopause",
                       boundary_km: float = BOUNDARY_KM) -> tuple[dict, dict]:
    """
    Move a profile to the measurements at the observer.

    Parameters
    ----------
    atm : dict
        The profile: a merged sounding, extended down to the observer
        (:func:`extend_to`), or the climatology alone.
    obs_height : float
        Observer height [km]; a level is inserted there if absent.
    lat : float
        Latitude [degrees].
    temp : float or None
        Air temperature measured at the observer [K].
    rh : float or None
        Relative humidity over water measured at the observer [%].
    pres : float or None
        Pressure measured at the observer [hPa].
    temp_taper : str
        ``'boundary'`` (over a sounding): the temperature offset tapers to
        zero ``boundary_km`` above the observer; ``'tropopause'`` (the
        climatology alone): at the profile's tropopause.
    boundary_km : float
        Depth above the observer over which the humidity offset, and with
        ``'boundary'`` the temperature offset, taper to none.

    Returns
    -------
    atm : dict
        Adjusted profile, heights rebuilt hydrostatically from the observer;
        the input itself when nothing is measured.
    info : dict
        ``dT`` [K], ``h2o_factor``, ``pres_factor``, ``z_taper_T`` [km] (where
        the temperature offset reaches zero), and the profile's own values at
        the observer before the adjustment, ``T_profile`` [K], ``p_profile``
        [hPa], ``rh_profile`` [%].  Empty when nothing is measured.

    Raises
    ------
    SoundingError
        With ``'tropopause'``, if the observer is above the tropopause.
    ValueError
        For an unknown ``temp_taper``.
    """
    if temp_taper not in TEMP_TAPERS:
        raise ValueError(f"temp_taper {temp_taper!r}: expected one of {TEMP_TAPERS}")
    if temp is None and rh is None and pres is None:
        return atm, {}
    atm = _with_level(atm, obs_height)
    z = np.asarray(atm["HGT"], float)
    p = np.asarray(atm["PRE"], float)
    t = np.asarray(atm["TEM"], float)
    h = np.asarray(atm["H2O"], float)
    i_obs = int(np.argmin(np.abs(z - obs_height)))
    t_prof, p_prof = float(t[i_obs]), float(p[i_obs])
    rh_prof = float(100.0 * h[i_obs] * 1e-6 * p_prof
                    / saturation_vapour_pressure(t_prof - 273.15))
    _warn_divergence(temp, pres, t_prof, p_prof, obs_height)

    f_p = 1.0 if pres is None else pres / p_prof
    p = p * f_p

    dT = 0.0 if temp is None else temp - t_prof
    if temp_taper == "tropopause":
        z_end = tropopause_height(z, t)
        if z_end <= obs_height:
            raise SoundingError(f"Observer at {obs_height} km is above the tropopause "
                                f"({z_end:.1f} km) of the climatology")
        t = t + dT * np.clip((z_end - z) / (z_end - obs_height), 0.0, 1.0)
    else:
        z_end = obs_height + boundary_km
        t = t + dT * _taper(z, obs_height, boundary_km)

    f_h = 1.0
    if rh is not None:
        e_sat = saturation_vapour_pressure(t[i_obs] - 273.15)
        rh_now = 100.0 * h[i_obs] * 1e-6 * p[i_obs] / e_sat
        f_h = rh / rh_now
    h = h * (1.0 + (f_h - 1.0) * _taper(z, obs_height, boundary_km))

    out = dict(atm)
    out.update(PRE=p, TEM=t, H2O=h)
    out["HGT"] = hypsometric_heights(p, t, h, lat, i_obs, obs_height)
    info = {"dT": float(dT), "h2o_factor": float(f_h), "pres_factor": float(f_p),
            "z_taper_T": float(z_end), "T_profile": t_prof, "p_profile": p_prof,
            "rh_profile": rh_prof}
    logger.info("Profile moved to the observer at %.3f km: %+.2f K (tapering to %.1f km, "
                "%s), H2O x%.3f over %.1f km, pressure x%.5f", obs_height, dT, z_end,
                "over the sounding" if temp_taper == "boundary" else "the tropopause",
                f_h, boundary_km, f_p)
    return out, info


def _warn_divergence(temp: float | None, pres: float | None, t_prof: float,
                     p_prof: float, obs_height: float) -> None:
    """Warn of an entry far from the profile at the observer (applied either way)."""
    if temp is not None and abs(temp - t_prof) > TEMP_WARN_K:
        logger.warning(
            "obs_temp %.2f K is %+.1f K from the profile at obs_height %.3f km "
            "(%.2f K); applied. A sunlit thermometer reads warm",
            temp, temp - t_prof, obs_height, t_prof)
    if pres is not None and abs(pres - p_prof) > PRES_WARN_HPA:
        logger.warning(
            "obs_pres %.2f hPa is %+.1f hPa from the profile at obs_height %.3f km "
            "(%.2f hPa); applied. Check obs_height and the barometer",
            pres, pres - p_prof, obs_height, p_prof)


def extend_to(atm: dict, obs_height: float, lat: float) -> dict:
    """
    Add a level at ``obs_height`` below the profile's bottom.

    Temperature by a 6.5 K/km lapse rate, gases held, pressure hydrostatic.
    A profile already reaching the observer is returned unchanged.
    """
    z = np.asarray(atm["HGT"], float)
    if obs_height >= z[0] - 1e-6:
        return atm
    dz = z[0] - obs_height
    t0 = float(atm["TEM"][0]) + EXTEND_LAPSE * dz
    tv = float(virtual_temperature(np.array([0.5 * (t0 + atm["TEM"][0])]),
                                   np.array([atm["H2O"][0]]))[0])
    g = float(normal_gravity(lat, 0.5e3 * (z[0] + obs_height)))
    p0 = float(atm["PRE"][0]) * np.exp(M_DRY * g * dz * 1e3 / (R_GAS * tv))
    out = {}
    for k, v in atm.items():
        if k == "header":
            out[k] = v
            continue
        v = np.asarray(v, float)
        first = {"HGT": obs_height, "PRE": p0, "TEM": t0}.get(k, v[0])
        out[k] = np.concatenate([[first], v])
    logger.info("Profile extended %.0f m down to the observer at %.3f km "
                "(%.1f K, %.1f hPa)", dz * 1e3, obs_height, t0, p0)
    return out


def _with_level(atm: dict, z_new: float) -> dict:
    """The profile with a level at ``z_new`` (ln p, T, ln v interpolated)."""
    z = np.asarray(atm["HGT"], float)
    if np.any(np.isclose(z, z_new, atol=1e-6)) or not (z[0] < z_new < z[-1]):
        return atm
    i = int(np.searchsorted(z, z_new))
    out = {}
    for k, v in atm.items():
        if k == "header":
            out[k] = v
            continue
        v = np.asarray(v, float)
        if k == "HGT":
            new = z_new
        elif k == "TEM":
            new = np.interp(z_new, z, v)
        else:
            new = np.exp(np.interp(z_new, z, np.log(np.maximum(v, 1e-30))))
        out[k] = np.insert(v, i, new)
    return out


def _ordered(atm: dict, clim: dict) -> dict:
    """Keys in the climatology's order, header first."""
    out = {"header": list(clim.get("header", []))}
    for k in clim:
        if k != "header":
            out[k] = np.asarray(atm[k], float)
    return out


# =============================================================================
# Writing
# =============================================================================

_UNITS = {"HGT": "km", "PRE": "mb", "TEM": "K"}


def atm_text(atm: dict, header: list[str]) -> str:
    """
    An RFM ``.atm`` file as text.

    Values are written in ``%.6e``: rfmwrapper's ``writeAtm`` uses ``%.5f``,
    which writes the 2e-5 hPa top of a FASCOD profile as 0.00002.

    Parameters
    ----------
    atm : dict
        Profile, levels from the bottom up.
    header : list of str
        Comment lines (without the leading ``!``).

    Returns
    -------
    str
    """
    n = len(atm["HGT"])
    lines = [f"! {h}" for h in header]
    lines.append(f"{n:5d}  ! No.Levels in profiles")
    for k, v in atm.items():
        if k == "header":
            continue
        lines.append(f"*{k} [{_UNITS.get(k, 'ppmv')}]")
        vals = [f"{x:.6e}" for x in np.asarray(v, float)]
        for i in range(0, n, 5):
            lines.append(", ".join(vals[i:i + 5]))
    lines.append("*END")
    return "\n".join(lines) + "\n"


def write_profile(atm: dict, directory: str | Path, header: list[str]) -> Path:
    """
    Write a profile under a content-hashed name.

    Parameters
    ----------
    atm : dict
        Profile.
    directory : str or Path
        Destination directory (created if absent).
    header : list of str
        Comment lines; they are not part of the hash, so the same profile
        from two runs is one file.

    Returns
    -------
    Path
        ``<directory>/profile_<hash16>.atm``.
    """
    body = atm_text(atm, [])
    digest = hashlib.sha256(body.encode()).hexdigest()[:16]
    path = Path(directory) / f"profile_{digest}.atm"
    path.parent.mkdir(parents=True, exist_ok=True)
    if not path.exists():
        tmp = path.with_suffix(".tmp")
        tmp.write_text(atm_text(atm, header))
        tmp.replace(path)
    return path


def check_profile(atm: dict) -> None:
    """
    Raise if a profile is not one RFM can use.

    Raises
    ------
    SoundingError
        Heights not increasing, pressure not decreasing, non-positive
        temperature or negative mixing ratios.
    """
    z, p, t = (np.asarray(atm[k], float) for k in ("HGT", "PRE", "TEM"))
    if np.any(np.diff(z) <= 0):
        raise SoundingError("Built profile: heights do not increase")
    if np.any(np.diff(p) >= 0):
        raise SoundingError("Built profile: pressure does not decrease")
    if np.any(t <= 0) or not np.all(np.isfinite(t)):
        raise SoundingError("Built profile: non-positive or missing temperature")
    for g in _gases(atm):
        if np.any(~np.isfinite(atm[g])) or np.any(np.asarray(atm[g]) < 0):
            raise SoundingError(f"Built profile: invalid {g} mixing ratios")
