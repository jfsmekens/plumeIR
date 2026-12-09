"""
build_solar_reference — reference pre-computation for the solar occultation
geometry.

Ground-based sun tracking.  Pure transmittance: the solar beam is attenuated
by the slant atmospheric column (and an optional plume).

Builds, for one fit window:
  - One :class:`~plumeIR.reference.slant_table.SlantODTable` per ambient gas
    (``slant_tables``): the gas's slant optical depth at the a priori profile
    against solar elevation, from rfmwrapper's upward ray traced through
    spherical shells with refraction (``slant_path='ray_traced'``), or its
    plane-parallel counterpart from the same ray at 90° (``'plane_parallel'``).
    Continuum gases carry the self-continuum part for ``s·OD + (s²−s)·B``.
    Each table also holds the a priori slant and vertical columns.
  - Optional plume gas / aerosol LUTs (volcanic occultation), reusing the
    layer-geometry plume machinery; the plume is a slant column, not scaled
    by any airmass.

The elevation is a fixed per-spectrum input, applied in the forward model by
querying the tables; nothing here depends on it.

NOTE: RFM-calling paths are not unit-tested in CI (need the binary).
"""

from __future__ import annotations

import logging
from pathlib import Path

import numpy as np

from plumeIR.config.objects import (
    FitWindowConfig, GeometryType, ModelConfig, Retrieval, SolarGeometry,
)
from plumeIR.parameters.parameter import ParameterSet
from plumeIR.constants import H2SO4_AQ
from plumeIR.reference.aero_lut import AerosolLUT
from plumeIR.reference.gas_lut import GasLUT
from plumeIR.reference.reference import (
    Reference, _reference_cache_key, _resolve_cache_dir, _save_reference,
    load_cached_reference,
)
from plumeIR.reference.solar_spectrum import (atlas_digest, locate_solar_spectrum,
                                              read_solar_spectrum,
                                              solar_transmittance_on_grid)
from plumeIR.reference.slant_table import (
    _SCHEMA_VERSION as _SLANT_SCHEMA, SlantODTable, node_elevations,
)
from plumeIR.exceptions import ReferenceComputationError
from plumeIR.standards import AERO_DEFAULTS, GAS_DEFAULTS, AERO_R0_NODES, plume_temp_nodes_for
from plumeIR.units import vmr_to_scd

logger = logging.getLogger(__name__)


# =============================================================================
# Top-level builder
# =============================================================================

def build_solar_reference(
    window:    FitWindowConfig,
    geometry:  SolarGeometry,
    retrieval: Retrieval,
    model:     ModelConfig,
    params:    ParameterSet,
    cache_dir: Path | None = None,
    recompute: bool = False,
) -> Reference:
    """
    Build the solar-geometry :class:`Reference` for a fit window.

    Parameters
    ----------
    window : FitWindowConfig
        Spectral window and species configuration.  ``atm_gases`` are
        ambient gases fitted by profile scaling.
    geometry : SolarGeometry
        Solar geometry (observer height, atmosphere path, optional plume).
    retrieval : Retrieval
        Retrieval flags.
    model : ModelConfig
        Model resolution.
    params : ParameterSet
        Parameter set for this window.
    cache_dir : Path or None
        Cache directory.
    recompute : bool
        Ignore cache and recompute.

    Returns
    -------
    Reference
        With ``slant_tables`` (one per ambient gas), optional plume gas /
        aerosol LUTs, the resolved ``plume_temp`` and ``geometry_type ==
        SOLAR``.
    """
    from rfmwrapper import readAtm

    cache_dir = _resolve_cache_dir(cache_dir, model)

    # Whole-reference cache under the shared key (as layer and emission):
    # every geometry field, the profile's contents, the parameters' reference
    # columns, plus the node grids and the rfmwrapper version.  The slant and
    # plume tables are cached under their own keys besides, so a changed
    # input that does not reach them costs only a reassembly.
    import rfmwrapper
    # The solar line spectrum is always on; a
    # missing atlas fails here, before any cache lookup or RFM run.
    atlas = locate_solar_spectrum()
    cache_key = _reference_cache_key(
        window, geometry, retrieval, model, params,
        extra=(plume_temp_nodes_for(geometry, step=model.plume_temp_step),
               AERO_R0_NODES, node_elevations(geometry.min_elev),
               f"slant-schema{_SLANT_SCHEMA}", f"rfmwrapper{rfmwrapper.__version__}",
               f"solar-atlas{atlas_digest(atlas)}"),
    )
    cache_file = cache_dir / f"reference_{cache_key[:16]}.pkl"
    cached = load_cached_reference(cache_file, recompute, window.label)
    if cached is not None:
        return cached

    wn_start = window.wn_start - model.model_padding
    wn_stop  = window.wn_stop  + model.model_padding
    nperwn   = model.nperwn

    atm = readAtm(str(geometry.atm_path))
    logger.info(
        "Building solar Reference for '%s' [%.0f–%.0f cm⁻¹], obs=%.2f km",
        window.label, window.wn_start, window.wn_stop, geometry.obs_height,
    )

    # ------------------------------------------------------------------
    # Ambient gases: slant OD tables against elevation
    # ------------------------------------------------------------------
    nodes = node_elevations(geometry.min_elev)
    slant_tables: dict[str, SlantODTable] = {}
    wn_out = None
    for gas in window.atm_gases:
        table = SlantODTable.load_or_compute(
            cache_dir, recompute,
            gas=gas, atm_path=Path(geometry.atm_path), h_obs=geometry.obs_height,
            wn_start=wn_start, wn_stop=wn_stop, nperwn=nperwn, nodes=nodes,
            continuum=gas in window.continuum_gases,
            slant_path=geometry.slant_path,
        )
        slant_tables[gas] = table
        wn_out = table.wn

    if wn_out is None:
        # No atmospheric gases — synthesise the model grid
        wn_out = np.arange(wn_start, wn_stop, 1.0 / nperwn)

    # ------------------------------------------------------------------
    # Optional plume layer (volcanic occultation)
    # ------------------------------------------------------------------
    gas_luts:  dict[str, GasLUT]     = {}
    aero_luts: dict[str, AerosolLUT] = {}
    plume_temp: float | None = None

    if window.plume_gases or window.plume_aero:
        plume_thickness = geometry.plume_thickness or 0.5
        # Plume temperature: explicit, else from the profile at plume altitude
        if geometry.plume_temp is not None:
            plume_temp = geometry.plume_temp
        elif geometry.plume_height is not None:
            plume_temp = float(np.interp(
                geometry.plume_height, atm["HGT"], atm["TEM"]
            ))
        else:
            raise ReferenceComputationError(
                f"Solar window '{window.label}' models a plume "
                f"({window.plume_gases + window.plume_aero}) but the geometry "
                f"sets neither plume_temp nor plume_height, so its temperature "
                f"is unknown. A plume near equilibrium takes the profile "
                f"temperature at its altitude: set plume_height (or plume_temp)."
            )
        # Pressure from the profile at the plume's height, as emission does
        # (it was hard-coded at 1013 mbar): it sets
        # the pressure broadening in the plume tables, not the column.
        # Without a plume_height (an explicit plume_temp alone) the plume is
        # taken at the observer.
        plume_alt = (geometry.plume_height if geometry.plume_height is not None
                     else geometry.obs_height)
        plume_pres = float(np.interp(plume_alt, np.asarray(atm["HGT"], dtype=float),
                                     np.asarray(atm["PRE"], dtype=float)))
        logger.info("Solar plume at %.2f km: %.2f K, %.1f mbar (%s)",
                    plume_alt, plume_temp, plume_pres,
                    "plume_temp set" if geometry.plume_temp is not None
                    else "ambient from the profile")

        for species in window.plume_gases:
            if species in params:
                ref_scd = params[species].ref_column
            else:
                ref_conc = GAS_DEFAULTS.get(species, {}).get("conc", 1.0)
                ref_scd  = vmr_to_scd(ref_conc, plume_thickness,
                                      temp=plume_temp, pres=plume_pres)
            gas_luts[species] = GasLUT.load_or_compute(
                species=species, wn_start=wn_start, wn_stop=wn_stop, nperwn=nperwn,
                temp_nodes=plume_temp_nodes_for(geometry, plume_temp,
                                                step=model.plume_temp_step),
                pathlength=plume_thickness,
                pres=plume_pres, ref_scd=float(ref_scd),
                continuum=species in window.continuum_gases,
                cache_dir=cache_dir, recompute=recompute,
            )

        for species in window.plume_aero:
            if species in params:
                ref_mass = params[species].ref_column
            else:
                ref_conc = AERO_DEFAULTS.get(species, {}).get("conc", 1e-3)
                ref_mass = ref_conc * plume_thickness * 1e3
            if species == H2SO4_AQ:
                aero_luts[species] = AerosolLUT.build_h2so4_2d(
                    wn=wn_out, ref_mass_g_m2=float(ref_mass), with_absorption=False,
                )
            else:
                aero_luts[species] = AerosolLUT.build_1d(
                    species=species, wn=wn_out, r0_nodes_um=AERO_R0_NODES,
                    ref_mass_g_m2=float(ref_mass), with_absorption=False,
                    cache_dir=cache_dir, recompute=recompute,
                )

    wn_atlas, t_atlas = read_solar_spectrum(atlas)
    solar_t = solar_transmittance_on_grid(wn_atlas + geometry.solar_shift,
                                          t_atlas, wn_out)
    logger.info("Solar lines from '%s': deepest %.1f%% in the model grid of '%s'",
                atlas.name, 100 * (1 - solar_t.min()), window.label)

    ref = Reference(
        wn=wn_out,
        gas_luts=gas_luts,
        aero_luts=aero_luts,
        geometry_type=GeometryType.SOLAR,
        slant_tables=slant_tables,
        plume_temp=plume_temp,
        solar_transmittance=solar_t,
    )
    _save_reference(ref, cache_file)
    logger.info("✓ Solar Reference for '%s' built", window.label)
    return ref
