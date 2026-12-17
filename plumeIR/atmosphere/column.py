"""
The dry-air column above the observer, for Xgas.

``Xgas = VCD_gas / C_dry``, the column-averaged dry-air mole fraction, with
the dry-air column from the pressure at the observer (the TCCON / COCCON
form without O2):

    C_dry = P_obs / (ḡ·m_dry) − C_H2O · m_H2O / m_dry

``P_obs`` is ``*GEOMETRY obs_pres`` when given, else the profile's pressure
at ``obs_height`` (decided 2026-12-02, developer: no separate surface
pressure key).  With a pressure column in ``*GEOMETRY obs_log`` it is the
logged pressure at each spectrum's time (:meth:`DryAirColumn.for_spectrum`;
DEFER-31, 2026-12-16): ``ḡ`` and the profile are those of the log's median,
and the air column scales with the pressure.  ``ḡ`` is the gravity weighted by the mass of the column
above the observer, from the profile and normal gravity at the site
latitude.  ``C_H2O`` is the H2O vertical column fitted in the same window
where H2O is fitted there, else the profile's own.

The vertical columns the fits report come from the slant tables, which
integrate number density along the ray (section 4.1).  The pressure form
above uses the same physics: for a hydrostatic profile ``P/(ḡ·m_dry) −
C_H2O·m_H2O/m_dry`` equals the integral of the dry-air number density, to
the profile's hydrostatic residual (≤ 0.04% for the FASCOD profiles).
"""

from __future__ import annotations

import functools
import logging
from dataclasses import dataclass, field, replace
from pathlib import Path

import numpy as np

from plumeIR.atmosphere.profile import M_DRY, M_H2O, normal_gravity
from plumeIR.exceptions import PlumeIRError

logger = logging.getLogger(__name__)

N_A = 6.02214076e23            # mol⁻¹
K_B = 1.380649e-23             # J K⁻¹

#: Height step of the column integrals [m].
_DZ_M = 10.0


@dataclass(frozen=True)
class DryAirColumn:
    """
    The air above the observer, once per run.

    Attributes
    ----------
    p_obs : float
        Pressure at the observer [hPa].
    p_source : str
        ``"obs_pres"`` (configured) or ``"profile"`` (the profile at
        ``obs_height``).
    g_mean : float
        Gravity weighted by the column's mass [m s⁻²].
    air_column : float
        ``P_obs / (ḡ·m_dry)`` [molec cm⁻²]: the column the air's weight
        implies if it were all dry air; the H2O term is taken off per fit.
    h2o_prior : float
        The profile's H2O vertical column above the observer [molec cm⁻²],
        used where a window does not fit H2O.
    profile_dry : float
        The profile's dry-air column by density integration [molec cm⁻²],
        for the record: equals ``air_column − h2o_prior·m_H2O/m_dry`` when
        ``P_obs`` is the profile's own pressure.
    pressures : dict
        Spectrum id → the pressure at the observer then [hPa], from
        ``obs_log``; empty when the pressure is one value for the run.
    """
    p_obs:       float
    p_source:    str
    g_mean:      float
    air_column:  float
    h2o_prior:   float
    profile_dry: float
    pressures:   dict = field(default_factory=dict, repr=False, compare=False)

    def for_spectrum(self, spectrum_id: str) -> "DryAirColumn":
        """
        The column for one spectrum: at its logged pressure, where the run
        has ``pressures``; else this column.

        The air column scales with the pressure (``P/(ḡ·m_dry)``, ``ḡ`` the
        median profile's); the a priori H2O column is the profile's.
        """
        p = self.pressures.get(spectrum_id)
        if p is None:
            return self
        return replace(self, p_obs=float(p), p_source="obs_log",
                       air_column=self.air_column * float(p) / self.p_obs, pressures={})

    def with_pressures(self, pressures: dict) -> "DryAirColumn":
        """This column with per-spectrum pressures (spectrum id → [hPa])."""
        return replace(self, pressures=dict(pressures))

    def dry(self, h2o_column: float | np.ndarray) -> float | np.ndarray:
        """
        The dry-air column for a given H2O vertical column.

        Parameters
        ----------
        h2o_column : float or np.ndarray
            H2O vertical column [molec cm⁻²].

        Returns
        -------
        float or np.ndarray
            ``air_column − h2o_column·m_H2O/m_dry`` [molec cm⁻²].
        """
        return self.air_column - np.asarray(h2o_column, dtype=float) * (M_H2O / M_DRY)

    def summary_lines(self) -> list[str]:
        """Lines for ``summary.txt``."""
        src = ("obs_pres" if self.p_source == "obs_pres"
               else "the profile at obs_height")
        if self.pressures:
            p = np.array(list(self.pressures.values()), float)
            src = (f"the obs_log median; per spectrum the logged pressure, "
                   f"{p.min():.2f}-{p.max():.2f} hPa")
        return [
            f"dry air         P_obs {self.p_obs:.2f} hPa ({src}), "
            f"mean gravity {self.g_mean:.4f} m/s2",
            f"                air column {self.air_column:.5e} molec/cm2, "
            f"a priori H2O {self.h2o_prior:.4e}, "
            f"profile dry air {self.profile_dry:.5e}",
        ]


def dry_air_column(atm_path: str | Path, obs_height: float, lat: float,
                   obs_pres: float | None = None) -> DryAirColumn:
    """
    The dry-air column above the observer from an RFM profile.

    Parameters
    ----------
    atm_path : str or Path
        RFM ``.atm`` profile (``HGT`` [km], ``PRE`` [hPa], ``TEM`` [K],
        ``H2O`` [ppmv]); the profile built for the day when ``sounding`` is
        set.
    obs_height : float
        Observer altitude [km].
    lat : float
        Latitude [degrees], for gravity.
    obs_pres : float or None
        Measured pressure at the observer [hPa]; None takes the profile's.

    Returns
    -------
    DryAirColumn

    Raises
    ------
    PlumeIRError
        If the profile has no H2O or does not reach the observer.
    """
    path = Path(atm_path)
    st = path.stat()
    return _cached(str(path.resolve()), st.st_mtime_ns, st.st_size,
                   float(obs_height), float(lat),
                   None if obs_pres is None else float(obs_pres))


@functools.lru_cache(maxsize=8)
def _cached(path: str, _mtime: int, _size: int, obs_height: float, lat: float,
            obs_pres: float | None) -> DryAirColumn:
    from rfmwrapper import readAtm

    atm = readAtm(path)
    if "H2O" not in atm:
        raise PlumeIRError(f"The profile {Path(path).name} has no H2O, which the "
                           f"dry-air column for Xgas needs")
    z = np.asarray(atm["HGT"], dtype=float) * 1e3
    p = np.asarray(atm["PRE"], dtype=float) * 100.0
    t = np.asarray(atm["TEM"], dtype=float)
    q = np.asarray(atm["H2O"], dtype=float) * 1e-6
    z_obs = obs_height * 1e3
    if not z[0] - 1.0 <= z_obs < z[-1]:
        raise PlumeIRError(
            f"obs_height {obs_height} km is outside the profile "
            f"{Path(path).name} ({z[0] / 1e3:g}-{z[-1] / 1e3:g} km)")

    # Fine grid from the observer to the top: ln p and T linear in z, H2O
    # log-linear, as the hydrostatic rebuild (atmosphere/profile.py) assumes.
    zz = np.arange(z_obs, z[-1], _DZ_M)
    zz = np.append(zz, z[-1])
    pp = np.exp(np.interp(zz, z, np.log(p)))
    tt = np.interp(zz, z, t)
    qq = np.exp(np.interp(zz, z, np.log(np.maximum(q, 1e-30))))
    n_air = pp / (K_B * tt)                                   # molec m⁻³
    rho = n_air * ((1.0 - qq) * M_DRY + qq * M_H2O) / N_A     # kg m⁻³
    g = normal_gravity(lat, zz)

    mass = np.trapezoid(rho, zz)
    g_mean = float(np.trapezoid(rho * g, zz) / mass)
    h2o = float(np.trapezoid(n_air * qq, zz)) * 1e-4
    dry = float(np.trapezoid(n_air * (1.0 - qq), zz)) * 1e-4

    p_profile = float(pp[0]) / 100.0
    if obs_pres is None:
        p_obs, source = p_profile, "profile"
    else:
        p_obs, source = obs_pres, "obs_pres"
    air = p_obs * 100.0 / (g_mean * M_DRY / N_A) * 1e-4
    result = DryAirColumn(p_obs=p_obs, p_source=source, g_mean=g_mean,
                          air_column=air, h2o_prior=h2o, profile_dry=dry)
    logger.info("Dry-air column above %.3f km: P_obs %.2f hPa (%s), mean gravity "
                "%.4f m/s2, %.5e molec/cm2 less H2O", obs_height, p_obs, source,
                g_mean, air)
    return result
