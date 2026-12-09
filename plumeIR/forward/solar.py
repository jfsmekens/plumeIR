"""
Solar-occultation forward model for plumeIR v3.

Pure transmittance: the solar beam attenuated along the slant path through
the atmosphere and an optional plume:

    F = solar_continuum(poly) · S_sun · exp(−OD_atm(e) − OD_plume)   →  ILS, shift, offset

``S_sun`` is the solar line spectrum (the ACE-FTS atlas, always on in a
built reference; :mod:`plumeIR.reference.solar_spectrum`) raised to
``solar_strength`` (held at 1 unless configured or fitted); 1 for a
reference made without one (tests).

Key points:
  - Ambient gases are fitted by **profile scaling** (à la COCCON/PROFFAST):
    each gas's slant optical depth at the a priori profile comes from its
    :class:`~plumeIR.reference.slant_table.SlantODTable`, queried once at this
    spectrum's true solar elevation ``e``, and is scaled by the gas's
    parameter ``s``: ``s·OD + (s² − s)·B``, with ``B`` the self-continuum part
    of a continuum gas.  The tables are ray-traced (spherical shells,
    refraction) or plane-parallel, per ``GEOMETRY.slant_path``.
  - **The elevation is a fixed per-spectrum input**, not a fit parameter:
    fitting it would be degenerate with the column scalings.  It comes from
    the ephemeris at the spectrum's UTC time (:mod:`plumeIR.preprocess.sun`).
  - **The plume is a slant column**: its tables
    give the optical depth along the line of sight directly, with no airmass.
  - No emission term (the solar beam dominates).
  - The solar continuum is carried by the background polynomial; the solar
    lines by ``S_sun`` from a solar atlas when one is configured
    (:mod:`plumeIR.reference.solar_spectrum`).
"""

from __future__ import annotations

import logging

import numpy as np

from plumeIR.forward.base import (
    ForwardModel,
    apply_ils,
    apply_shift_offset,
    build_background_poly,
    gas_optical_depth,
)
from plumeIR.forward.ils import ILSKernel, broad_kernel_args, kernel_trim_fov, make_ils
from plumeIR.config.objects import FitWindowConfig, Retrieval, SolarGeometry
from plumeIR.parameters.parameter import ParameterKind, ParameterSet
from plumeIR.reference.reference import Reference
from plumeIR.reference.slant_table import SlantQuery

logger = logging.getLogger(__name__)


class SolarForwardModel(ForwardModel):
    """
    Solar-occultation transmittance forward model.

    Parameters
    ----------
    reference : Reference
        Solar reference: ``slant_tables`` (one per ambient gas) and optional
        plume gas/aerosol LUTs.
    params : ParameterSet
        Immutable parameter set.
    geometry : SolarGeometry
        Solar geometry.
    retrieval : Retrieval
        Retrieval configuration (ILS, apodization).
    window : FitWindowConfig
        Spectral window and species configuration.
    wn_meas : np.ndarray
        Measurement wavenumber grid [cm⁻¹].
    elevation : float
        True solar elevation of THIS spectrum [deg]: a fixed input, not a fit
        parameter.
    sigma_elev : float
        1σ uncertainty of ``elevation`` [deg] (ephemeris and pointing,
        :mod:`plumeIR.preprocess.sun`), for the systematic errors of the
        vertical columns and airmasses (:meth:`column_references`).

    Raises
    ------
    ValueError
        Without ambient gases or plume gases, without a slant table for an
        ambient gas, at an elevation outside the tables, or with plume gases
        but no plume temperature.
    """

    def __init__(
        self,
        reference: Reference,
        params:    ParameterSet,
        geometry:  SolarGeometry,
        retrieval: Retrieval,
        window:    FitWindowConfig,
        wn_meas:   np.ndarray,
        elevation: float,
        sigma_elev: float = 0.0,
    ) -> None:
        self.ref       = reference
        self.params    = params
        self.geometry  = geometry
        self.retrieval = retrieval
        self.window    = window
        self.wn_meas   = np.asarray(wn_meas, dtype=float)
        self.elevation = float(elevation)
        self.sigma_elev = float(sigma_elev)

        if not window.atm_gases and not window.plume_gases:
            raise ValueError("SolarForwardModel needs ambient or plume gases")
        missing = [g for g in window.atm_gases if g not in reference.slant_tables]
        if missing:
            raise ValueError(
                f"SolarForwardModel: no slant table for {missing} (build the "
                f"reference with build_solar_reference)")
        # The ambient gases at this spectrum's elevation, once: the elevation
        # is fixed for the fit, so nothing is interpolated per call.
        self.slant: dict[str, SlantQuery] = {
            gas: reference.slant_tables[gas].query(self.elevation)
            for gas in window.atm_gases
        }

        # Plume gas temperature (fixed) for absorption-shape queries: the
        # configured value, else the one the reference resolved from the
        # profile at plume_height (equilibrated plume).  It fell back to 650 K, outside the solar table axis.
        self._plume_temp = (
            geometry.plume_temp if geometry.plume_temp is not None
            else reference.plume_temp
        )
        if window.plume_gases and self._plume_temp is None:
            raise ValueError(
                "SolarForwardModel: plume gases need a plume temperature "
                "(GEOMETRY.plume_temp, or plume_height to take it from the "
                "profile; build the reference with build_solar_reference)")

    # ------------------------------------------------------------------
    # Columns: slant, vertical, airmass
    # ------------------------------------------------------------------

    def _airmass_log_slope(self, gas: str) -> float:
        """``|d ln(airmass)/d el|`` of a gas at this elevation [deg⁻¹], from its table."""
        table = self.ref.slant_tables[gas]
        step = 0.01
        lo = max(self.elevation - step, float(table.el_true.min()))
        hi = min(self.elevation + step, 90.0)
        if hi <= lo:
            return 0.0
        m_lo, m_hi = table.query(lo).airmass, table.query(hi).airmass
        return abs(np.log(m_hi) - np.log(m_lo)) / (hi - lo)

    def plume_local_elevation(self) -> float:
        """
        Local elevation of the ray where it crosses ``plume_height`` [deg].

        The ray leaves the observer at the apparent elevation (from the slant
        tables; the true one without ambient gases) and, the Earth being
        round, crosses a higher level at a slightly larger elevation:
        ``cos(el_local) = (R + h_obs)·cos(el_app) / (R + h_plume)``, R =
        6371 km.  Refraction between the observer and the plume (a few km)
        bends it by much less than 0.01° and is left out.  Without
        ``plume_height`` the apparent elevation itself.
        """
        el_app = (next(iter(self.slant.values())).elev_apparent if self.slant
                  else self.elevation)
        h = self.geometry.plume_height
        if h is None:
            return float(el_app)
        r0, r = 6371.0 + self.geometry.obs_height, 6371.0 + h
        return float(np.degrees(np.arccos(np.clip(
            r0 * np.cos(np.radians(el_app)) / r, -1.0, 1.0))))

    def column_references(self) -> dict:
        """
        Per-spectrum column conversions, by parameter name.

        - Ambient gas (profile scaling ``s``): ``scd = s · SCD_prior(el)``,
          ``vcd = s · VCD_prior``, airmass ``SCD_prior / VCD_prior`` from its
          slant table; its systematic error ``|d ln m / d el| · σ_el``.
        - Plume gas or aerosol mass (already a slant column): ``scd`` through
          the parameter's ``ref_column``; ``vcd = scd · sin(el_local)``
          (:meth:`plume_local_elevation`: a thin, horizontally homogeneous
          layer); systematic error ``cot(el_local) · σ_el``.

        The slant columns carry no systematic error from the elevation: they
        are what the spectrum shows.

        Returns
        -------
        dict of str -> ColumnReference
        """
        from plumeIR.retrieval.results import ColumnReference

        refs: dict[str, ColumnReference] = {}
        for gas, q in self.slant.items():
            refs[self.window.atm_name(gas)] = ColumnReference(
                scd_ref=q.scd_prior, vcd_ref=q.vcd_prior, airmass=q.airmass,
                airmass_sys=self._airmass_log_slope(gas) * self.sigma_elev)
        plume = list(self.window.plume_gases) + list(self.window.plume_aero)
        if plume:
            el = np.radians(self.plume_local_elevation())
            sys_rel = float(np.cos(el) / np.sin(el) * np.radians(self.sigma_elev))
            for name in plume:
                ref = float(self.params[name].ref_column)
                refs[name] = ColumnReference(
                    scd_ref=ref, vcd_ref=ref * float(np.sin(el)),
                    airmass=float(1.0 / np.sin(el)), airmass_sys=sys_rel)
        return refs

    # ------------------------------------------------------------------
    # Optical depths
    # ------------------------------------------------------------------

    def _atm_optical_depth(self, p: dict) -> np.ndarray:
        """
        Slant optical depth of the ambient gases at the fitted scalings.

        Lines and the foreign continuum scale linearly with the column
        (``s``); the H2O self-continuum as its square, so a continuum gas's
        table carries ``B`` and the OD is exactly ``s·OD + (s² − s)·B``.
        """
        OD = np.zeros(self.ref.wn.size)
        for gas, q in self.slant.items():
            s = p[self.window.atm_name(gas)]
            OD = OD + s * q.od
            if q.cont is not None:
                OD = OD + (s * s - s) * q.cont
        return OD

    def _plume_optical_depth(self, p: dict) -> np.ndarray:
        """Optical depth of the plume gases and aerosols along the line of sight."""
        OD = np.zeros(self.ref.wn.size)
        for species in self.window.plume_gases:
            OD = OD + gas_optical_depth(
                self.ref.gas_luts[species], p[species], self._plume_temp
            )
        for species in self.window.plume_aero:
            lut     = self.ref.aero_luts[species]
            scaling = p[species]
            r0      = p[f"r0_{species}"]
            wt      = p.get(f"wt_{species}")
            OD = OD + scaling * lut.query(r0, wt)
        return OD

    # ------------------------------------------------------------------
    # High-resolution model
    # ------------------------------------------------------------------

    def model_highres(self, p_vec: np.ndarray) -> np.ndarray:
        """Transmittance × solar-continuum polynomial on the model grid (pre-ILS)."""
        p  = self.params.unpack(p_vec)
        wn = self.ref.wn

        poly_coeffs = [p[n] for n in self.params.names_by_kind(ParameterKind.POLYNOMIAL)]
        bg = build_background_poly(poly_coeffs, wn)

        T  = np.exp(-self._atm_optical_depth(p) - self._plume_optical_depth(p))
        solar = getattr(self.ref, "solar_transmittance", None)
        if solar is not None:
            strength = p.get("solar_strength", 1.0)
            T = T * (solar if strength == 1.0 else solar ** strength)
        return T * bg

    def continuum(self, p_vec: np.ndarray) -> np.ndarray:
        """The solar-continuum polynomial (+ offset)."""
        return self._polynomial_continuum(p_vec)

    # ------------------------------------------------------------------
    # ILS kernel
    # ------------------------------------------------------------------

    def _make_kernel(self, p: dict) -> ILSKernel:
        """Build the ILS kernel."""
        wn_model  = self.ref.wn
        nper_wn   = 1.0 / float(np.mean(np.diff(wn_model)))
        wn_center = 0.5 * (wn_model[0] + wn_model[-1])
        return make_ils(
            fov=p["fov"], max_opd=p.get("max_opd", self.retrieval.max_opd),
            nper_wn=nper_wn, wn_center=wn_center,
            apod_type=self.retrieval.apod_type,
            trim_opd=self.retrieval.max_opd,   # fixed length while max_opd varies
            trim_fov=kernel_trim_fov(self.params["fov"]),   # fixed length while fov varies
            **broad_kernel_args(p, self.params, self.retrieval),
        )

    # ------------------------------------------------------------------
    # Callable interface
    # ------------------------------------------------------------------

    def __call__(self, p_vec: np.ndarray) -> np.ndarray:
        p = self.params.unpack(p_vec)
        F = self.model_highres(p_vec)
        F = apply_ils(F, self._make_kernel(p))
        return apply_shift_offset(
            F, self.ref.wn, self.wn_meas,
            shift=p.get("shift", 0.0), offset=p.get("offset", 0.0),
        )
