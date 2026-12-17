"""
Config builder for plumeIR v3.

Constructs typed objects from a validated raw config dict.

Every section object takes its values, defaults and conversions from the key
catalogue (:mod:`plumeIR.config.keys`, M3d): a field of a config dataclass
with a catalogue key is filled from the config, or from the key's default for
the geometry, and converted by the key's type.  Only what is not one key's
value is written out here (fit window bounds, ratios, ``sigma_prior_*``,
``background_*``, whether ``max_opd`` / ``apod_type`` were set).

Three-tier species parameter priority (lowest → highest):
    1. ``standards.py``     — package-level baseline defaults
    2. ``*DEFAULTS``        — global overrides in this config file
    3. ``*FITn`` (future)   — reserved for per-window species overrides

The builder resolves the priority chain for every species parameter
before constructing the ParameterSet for each fit window.
"""

from __future__ import annotations

import logging
import math
from dataclasses import fields, replace
from pathlib import Path

import numpy as np

from plumeIR.constants import H2SO4_AQ
from plumeIR.exceptions import ConfigError
from plumeIR.config.keys import (
    AEROSOL, DEFAULTS_FIELDS, GAS, KEYS, PATTERNS, Key, split_species_field,
)
from plumeIR.config.validator import parse_ratio
from plumeIR.config.objects import (
    DataConfig,
    EmissionGeometry,
    FitWindowConfig,
    GeometryType,
    LayerGeometry,
    ModelConfig,
    PlotConfig,
    PreprocessConfig,
    Retrieval,
    SolarGeometry,
)
from plumeIR import standards
from plumeIR.parameters.parameter import Parameter, ParameterKind, ParameterSet
from plumeIR.standards import (
    AERO_DEFAULTS, GAS_DEFAULTS, ILS_DEFAULTS,
    ATM_TEMP_RANGE, PLUME_TEMP_RANGE, DEFAULT_PLUME_TEMP_STEP, H2O_VMR_NODES, H2O_SC_NODES,
    plume_temp_nodes_for,
    AERO_R0_NODES, H2SO4_R0_NODES, H2SO4_WT_NODES,
    EMISSION_DISTAL_GASES, DISTAL_GAS_SC_BOUNDS, SOLAR_STRENGTH_BOUNDS,
)
from plumeIR.units import rh_to_vmr, vmr_to_scd

logger = logging.getLogger(__name__)


# =============================================================================
# Top-level entry point
# =============================================================================

def resolve_plume_temp(geometry, profile_built: bool = False):
    """
    Fill an unset ``EmissionGeometry.plume_temp`` from the atmosphere profile.

    An advected plume cools adiabatically to ambient within minutes, so the
    temperature at ``plume_height`` is the right a priori.  Resolved here, in
    the orchestrator, rather than in :func:`build_geometry` — that stays a pure
    constructor — so that every downstream consumer (parameter bounds, the
    forward model, the results layer) sees a float.

    A profile that cannot be read is left unresolved rather than raised on:
    ``build_emission_reference`` resolves it again from the atmosphere it loads
    anyway, and that is the authoritative path.

    With ``*GEOMETRY sounding`` set the profile is not yet built when the
    config is, so this waits: :func:`plumeIR.series.prepare.prepare_run` calls it
    again with ``profile_built=True``.
    """
    if not isinstance(geometry, EmissionGeometry) or geometry.plume_temp is not None:
        return geometry
    if getattr(geometry, "sounding", None) is not None and not profile_built:
        # The profile is built in prepare_run (it may need the spectra's
        # times), which resolves plume_temp from it then.
        return geometry

    try:
        from rfmwrapper import readAtm
        atm  = readAtm(str(geometry.atm_path))
        temp = float(np.interp(
            geometry.plume_height,
            np.asarray(atm["HGT"], dtype=float),
            np.asarray(atm["TEM"], dtype=float),
        ))
    except Exception as exc:
        logger.debug(
            "Could not resolve plume_temp from '%s' (%s); deferring to the "
            "reference build", geometry.atm_path, exc,
        )
        return geometry

    logger.info("plume_temp not set; using ambient %.2f K at %.2f km",
                temp, geometry.plume_height)
    return replace(geometry, plume_temp=temp)


def build_from_config(path: str | Path) -> dict:
    """
    Parse, validate, and build all objects from a plumeIR config file.

    Reads the file with :func:`~plumeIR.config.parser.read_config` and hands
    the result to :func:`build_from_raw`, resolving relative paths against the
    config file's directory.

    Parameters
    ----------
    path : str or Path
        Path to the ``.ini`` config file.

    Returns
    -------
    dict
        As :func:`build_from_raw`.
    """
    from plumeIR.config.parser import read_config

    return build_from_raw(read_config(path), base_dir=Path(path).resolve().parent)


def build_from_raw(raw: dict, base_dir: str | Path | None = None, *,
                   check_files: bool = True) -> dict:
    """
    Validate and build all objects from a raw config dict.

    The in-memory counterpart of :func:`build_from_config`, for a client that
    holds the config as data (a GUI config editor) rather than as a file.

    Parameters
    ----------
    raw : dict
        Nested dict in the structure returned by
        :func:`~plumeIR.config.parser.read_config`: sections ``'DATA'``,
        ``'MODEL'``, ``'GEOMETRY'``, ``'RETRIEVAL'``, ``'DEFAULTS'`` and
        ``'fits'`` (a list of window dicts, each with a ``'_label'``).  Text
        values are converted by the catalogue's types first, as the parser
        would (:func:`~plumeIR.config.parser.normalise`).  Not modified.
    base_dir : str, Path or None
        Directory that relative paths in ``raw`` are resolved against
        (:func:`~plumeIR.config.paths.resolve_config_paths`).  ``None`` means
        the current working directory.
    check_files : bool
        Check that the files and folders the config names exist.  ``False``
        reopens a finished series' config, whose inputs are not read again.

    Returns
    -------
    dict with keys:
        ``'data'``     : :class:`~plumeIR.config.objects.DataConfig`
        ``'model'``    : :class:`~plumeIR.config.objects.ModelConfig`
        ``'geometry'`` : LayerGeometry | EmissionGeometry | SolarGeometry
        ``'retrieval'``: :class:`~plumeIR.config.objects.Retrieval`
        ``'windows'``  : list of :class:`~plumeIR.config.objects.FitWindowConfig`
        ``'params'``   : list of :class:`~plumeIR.parameters.parameter.ParameterSet`,
                         one per active fit window (same order as ``'windows'``)
        ``'plot'``     : :class:`~plumeIR.config.objects.PlotConfig`

    Raises
    ------
    ConfigError
        If the config fails validation.
    """
    from plumeIR.config.parser import normalise
    from plumeIR.config.paths import resolve_config_paths
    from plumeIR.config.validator import validate

    base = Path(base_dir) if base_dir is not None else Path.cwd()
    raw = resolve_config_paths(normalise(raw), base)
    validate(raw, check_files=check_files)

    data     = build_data_config(raw.get("DATA", {}))
    model    = build_model(raw["MODEL"])
    geometry = resolve_plume_temp(build_geometry(raw["GEOMETRY"], check_files=check_files))
    gtype    = _geometry_type(raw["GEOMETRY"])
    retrieval = build_retrieval(raw["RETRIEVAL"], gtype)
    preprocess = build_preprocess(raw.get("PREPROCESS", {}), gtype)
    resolved_defaults = _resolve_defaults(raw.get("DEFAULTS", {}))

    windows: list[FitWindowConfig] = []
    params:  list[ParameterSet]    = []

    for fit_raw in raw["fits"]:
        if not fit_raw.get("fit"):
            continue
        window = build_fit_window(fit_raw)
        windows.append(window)
        params.append(
            build_parameter_set(window, geometry, retrieval, resolved_defaults, model)
        )
    params = _apply_sigma_priors(params, retrieval.sigma_prior)

    plot = build_plot(raw.get("PLOT", {}))
    if plot.color_by is not None:
        # Here, not in the validator: the names come from the parameters.
        from plumeIR.quantities import QuantityError, QuantityTable
        labels = [w.label for w in windows]
        names = QuantityTable.for_windows(dict(zip(labels, windows)), dict(zip(labels, params)),
                                          geometry)
        try:
            names.canonical(plot.color_by)
        except QuantityError as exc:
            raise ConfigError(f"PLOT.color_by: {exc}") from exc

    logger.info(
        "Config loaded: geometry=%s, method=%s, %d active window(s)",
        gtype.name, retrieval.retrieval_method, len(windows),
    )

    return {
        "data":      data,
        "model":     model,
        "geometry":  geometry,
        "preprocess": preprocess,
        "retrieval": retrieval,
        "windows":   windows,
        "params":    params,
        "plot":      plot,
    }


def _apply_sigma_priors(
    params: list[ParameterSet],
    sigma_prior: dict[str, float],
) -> list[ParameterSet]:
    """
    Apply the ``*RETRIEVAL`` ``sigma_prior_<name>`` keys to the parameter sets.

    These set the OE prior 1σ of any parameter by name, including those that
    are not species (``fov``, ``shift``, ``poly0``), which the per-species
    ``sigma_prior`` field in ``*DEFAULTS`` cannot reach.  Where both name the
    same parameter, the ``*RETRIEVAL`` key wins.  Names match case-blind,
    because the parser lowercases keys (``sigma_prior_SO2`` arrives as
    ``so2``).

    Parameters
    ----------
    params : list of ParameterSet
        One per active window.
    sigma_prior : dict[str, float]
        Parameter name → prior 1σ, from ``Retrieval.sigma_prior``.

    Returns
    -------
    list of ParameterSet
        New sets with ``Parameter.sigma_prior`` replaced where named.

    Raises
    ------
    ConfigError
        If a name matches no parameter in any active window.
    """
    if not sigma_prior:
        return params
    wanted = {name.lower(): float(sigma) for name, sigma in sigma_prior.items()}
    known = {name.lower() for pset in params for name in pset.names()}
    unknown = sorted(set(wanted) - known)
    if unknown:
        raise ConfigError(
            f"RETRIEVAL: sigma_prior_ keys name no parameter of any active "
            f"window: {unknown}. Known parameters: "
            f"{sorted({n for pset in params for n in pset.names()})}"
        )
    return [
        ParameterSet([replace(p, sigma_prior=wanted[p.name.lower()])
                      if p.name.lower() in wanted else p for p in pset])
        for pset in params
    ]


# =============================================================================
# Section builders
# =============================================================================

def _flags(value: object) -> bool | tuple[str, ...] | None:
    """A ``flags`` value: True / False, or the names given (a tuple)."""
    if value is None or isinstance(value, bool):
        return value
    return (value,) if isinstance(value, str) else tuple(value)


def aerosol_switch(window_value: object, retrieval_value: object, species: str) -> bool:
    """
    Whether a flags switch is on for one species of a window.

    Used for the aerosol size and composition fits (``fit_r0``, ``fit_wt``)
    and the ambient part of a dual gas (``fit_dual_atm``).

    The window's value wins over ``*RETRIEVAL``'s when set; True / False
    switch every aerosol, a list only those named (2026-11-17, developer:
    e.g. ash's size fitted while the sulphate's is held).
    """
    value = window_value if window_value is not None else retrieval_value
    if isinstance(value, bool):
        return value
    return species in (value or ())


def _convert(key: Key, value: object) -> object:
    """A validated config value as the type its key declares."""
    if key.type == "bool":
        return bool(value)
    if key.type == "flags":
        return _flags(value)
    if key.type == "int":
        return int(value)
    if key.type == "float":
        return float(value)
    if key.type == "path":
        return Path(value)
    if key.type == "str":
        return str(value).lower() if key.ignore_case else str(value)
    return value


def _key_value(key: Key, raw: dict, geometry: str | None = None) -> object:
    """
    The value of ``key`` from a raw section, else its default, converted.

    ``None`` and an empty path both mean "not set".
    """
    value = raw.get(key.name)
    if value is None or (key.is_path and value == ""):
        value = key.default_for(geometry)
    return None if value is None else _convert(key, value)


def _section_kwargs(section: str, raw: dict, cls: type,
                    geometry: str | None = None,
                    skip: tuple[str, ...] = ()) -> dict[str, object]:
    """
    Keyword arguments for config dataclass ``cls`` from a raw section.

    Every field of ``cls`` that has a catalogue key in ``section`` is filled
    by :func:`_key_value`, except those in ``skip``; other fields are left to
    the caller.
    """
    return {f.name: _key_value(KEYS[(section, f.name)], raw, geometry)
            for f in fields(cls)
            if (section, f.name) in KEYS and f.name not in skip}


def build_data_config(raw: dict) -> DataConfig:
    """Build :class:`DataConfig` from the raw *DATA section dict."""
    return DataConfig(**_section_kwargs("DATA", raw, DataConfig))


def build_plot(raw: dict) -> PlotConfig:
    """Build :class:`PlotConfig` from the raw (optional) *PLOT section dict."""
    entries = raw.get("ratios")
    if entries is None:
        entries = []
    elif isinstance(entries, str):
        entries = [entries]
    pattern = PATTERNS["background"]
    background: dict[str, float] = {}
    for name, value in raw.items():
        part = pattern.match(name)
        if part is not None:
            # Keys arrive lower-cased (background_co2); restore the registry name.
            background[pattern.canonical(part)] = float(value)
    return PlotConfig(
        ratios     = tuple(parse_ratio(r) for r in entries),
        background = background,
        **_section_kwargs("PLOT", raw, PlotConfig, skip=("ratios",)),
    )


def build_model(raw: dict) -> ModelConfig:
    """Build :class:`ModelConfig` from the raw *MODEL section dict."""
    return ModelConfig(**_section_kwargs("MODEL", raw, ModelConfig))


_GEOMETRY_CLASSES = {
    GeometryType.LAYER:    (LayerGeometry, "layer"),
    GeometryType.EMISSION: (EmissionGeometry, "emission"),
    GeometryType.SOLAR:    (SolarGeometry, "solar"),
}


def _geometry_type(raw: dict) -> GeometryType:
    gtype = str(raw.get("type", "")).lower()
    return {
        "layer":    GeometryType.LAYER,
        "emission": GeometryType.EMISSION,
        "solar":    GeometryType.SOLAR,
    }[gtype]


def build_geometry(
    raw: dict,
    *,
    check_files: bool = True,
) -> LayerGeometry | EmissionGeometry | SolarGeometry:
    """
    Build the appropriate geometry dataclass from the raw *GEOMETRY dict.

    The observer measurements (``obs_temp``, ``obs_pres``, ``obs_rh``) are
    the single values, or the median of ``obs_log``'s column
    (:func:`plumeIR.atmosphere.observer.resolve_observer`, which reads the
    log).  The layer geometry takes temperature and pressure as its path's
    ``atm_temp`` and ``atm_pres`` (internal names, kept for the parameter and
    the gas tables), and ``plume_pres`` from the pressure unless set.

    Parameters
    ----------
    raw : dict
        The validated ``*GEOMETRY`` section.
    check_files : bool
        False when reopening a finished series' config: an unreadable
        ``obs_log`` then gives NaN instead of an error.

    Raises
    ------
    ConfigError
        For an unknown type, a quantity both single and logged, or a layer
        temperature or pressure in neither.
    """
    from plumeIR.atmosphere.observer import KEY_OF, QUANTITIES, resolve_observer
    try:
        cls, name = _GEOMETRY_CLASSES[_geometry_type(raw)]
    except KeyError:
        raise ConfigError(f"Unknown geometry type: {raw.get('type')}") from None
    kwargs = _section_kwargs("GEOMETRY", raw, cls, name)
    values, logged = resolve_observer(
        {q: raw.get(KEY_OF[q]) for q in QUANTITIES}, kwargs.get("obs_log"),
        check_files=check_files)
    if cls is LayerGeometry:
        for q in ("temp", "pres"):
            if values[q] is None:
                if check_files:
                    raise ConfigError(
                        f"GEOMETRY.{KEY_OF[q]}: required in the layer geometry, and "
                        f"obs_log ({Path(kwargs['obs_log']).name}) has no {q} column")
                values[q] = float("nan")
        kwargs.update(atm_temp=values["temp"], atm_pres=values["pres"], obs_rh=values["rh"])
        if kwargs.get("plume_pres") is None:
            kwargs["plume_pres"] = values["pres"]
    else:
        kwargs.update({KEY_OF[q]: values[q] for q in QUANTITIES})
    return cls(**kwargs)


def build_preprocess(raw: dict, geometry_type: GeometryType) -> PreprocessConfig:
    """Build :class:`PreprocessConfig` from the raw *PREPROCESS dict (optional)."""
    name = {GeometryType.LAYER: "layer", GeometryType.EMISSION: "emission",
            GeometryType.SOLAR: "solar"}[geometry_type]
    return PreprocessConfig(**_section_kwargs("PREPROCESS", raw, PreprocessConfig, name))


def build_retrieval(raw: dict, geometry_type: GeometryType) -> Retrieval:
    """Build :class:`Retrieval` from the raw *RETRIEVAL dict."""
    pattern = PATTERNS["sigma_prior"]
    sigma_prior: dict[str, float] = {}
    for key, val in raw.items():
        param_name = pattern.match(key)
        if param_name is not None and isinstance(val, (int, float)):
            sigma_prior[param_name] = float(val)

    return Retrieval(
        geometry_type      = geometry_type,
        # Whether the config set these: when not, the data file's values win
        # (spectra.resolve_instrument_ils).
        max_opd_explicit   = raw.get("max_opd")   is not None,
        apod_type_explicit = raw.get("apod_type") is not None,
        sigma_prior        = sigma_prior,
        # Per-geometry defaults (fit_dual_atm: layer True, solar False).
        **_section_kwargs("RETRIEVAL", raw, Retrieval,
                          {GeometryType.LAYER: "layer", GeometryType.EMISSION: "emission",
                           GeometryType.SOLAR: "solar"}[geometry_type]),
    )


def build_fit_window(raw: dict) -> FitWindowConfig:
    """Build :class:`FitWindowConfig` from a raw *FITn or *PATH section dict."""

    def _to_tuple(value: object) -> tuple[str, ...]:
        if value is None:
            return ()
        if isinstance(value, str):
            return (value,)
        return tuple(str(s) for s in value)

    fw = raw["fit_window"]
    return FitWindowConfig(
        label              = raw.get("_label", "FIT?"),
        wn_start           = float(fw[0]),
        wn_stop            = float(fw[1]),
        atm_gases          = _to_tuple(raw.get("atm_gases")),
        plume_gases        = _to_tuple(raw.get("plume_gases")),
        plume_aero         = _to_tuple(raw.get("plume_aero")),
        targets            = _to_tuple(raw.get("targets")),
        polydeg            = _key_value(KEYS[("FIT", "polydeg")], raw),
        fit_plume_temp     = raw.get("fit_plume_temp"),
        fit_atm_temp       = raw.get("fit_atm_temp"),
        model_plume_emission = raw.get("model_plume_emission"),
        fit_r0             = _flags(raw.get("fit_r0")),
        fit_wt             = _flags(raw.get("fit_wt")),
        fit_dual_atm       = _flags(raw.get("fit_dual_atm")),
        continuum_gases    = _to_tuple(raw.get("continuum")),
        plume_temp_from    = (str(raw["plume_temp_from"])
                              if raw.get("plume_temp_from") is not None else None),
        atm_temp_from      = (str(raw["atm_temp_from"])
                              if raw.get("atm_temp_from") is not None else None),
        shift_from         = (str(raw["shift_from"])
                              if raw.get("shift_from") is not None else None),
        tracer             = (str(raw["tracer"]).upper()
                              if raw.get("tracer") is not None else None),
    )


# =============================================================================
# Parameter resolution helpers
# =============================================================================

def _resolve_defaults(raw_defaults: dict) -> dict[str, dict[str, object]]:
    """
    Flatten the ``*DEFAULTS`` section into a nested dict:
        ``{SPECIES: {field: value, …}, …}``

    Keys use the ``{SPECIES}_{field}`` format.  The species/field boundary is
    found by :func:`plumeIR.config.keys.split_species_field`, which is
    also what the validator uses, so the two cannot disagree about where a key
    divides.

    Parameters
    ----------
    raw_defaults : dict
        The parsed ``*DEFAULTS`` section, keys lower-cased by the parser.

    Returns
    -------
    dict[str, dict[str, object]]
        Species (upper-case) → field (lower-case) → value.

    Raises
    ------
    ConfigError
        If a key does not end in a recognised field name.  Unknown keys are
        rejected rather than ignored: a silently dropped override is the exact
        failure this function used to produce.
    """
    resolved: dict[str, dict[str, object]] = {}
    for key, value in raw_defaults.items():
        split = split_species_field(key)
        if split is None:
            raise ConfigError(
                f"Unrecognised *DEFAULTS key '{key}': it ends in no known "
                f"field name. Expected {{SPECIES}}_{{field}}."
            )
        species, field = split
        resolved.setdefault(species, {})[field] = value
    return resolved


def _fallback(kind: str, field: str) -> object:
    """
    Last-resort value of a ``*DEFAULTS`` field, for a species that neither the
    config nor the ``standards`` table sets (``keys.DEFAULTS_FIELDS``).
    """
    return DEFAULTS_FIELDS[kind][field].default


def _species_param(
    species: str,
    field: str,
    window_overrides: dict,
    global_defaults: dict,
    standards_dict: dict,
    fallback: object = None,
) -> object:
    """
    Resolve a single species parameter using the three-tier priority chain.

    Priority (highest wins):
        window_overrides  → global_defaults → standards_dict → fallback
    """
    # Tier 1 placeholder: per-window species overrides (not yet implemented)
    val = window_overrides.get(species, {}).get(field)
    if val is not None:
        return val
    # Tier 2: *DEFAULTS section
    val = global_defaults.get(species, {}).get(field)
    if val is not None:
        return val
    # Tier 3: standards.py
    val = standards_dict.get(species, {}).get(field)
    if val is not None:
        return val
    return fallback


def _ref_conditions(
    geometry: LayerGeometry | EmissionGeometry | SolarGeometry,
) -> tuple[float, float, float, float, float, float]:
    """
    Return reference conditions for SCD conversion:
    ``(atm_path, atm_temp, atm_pres, plume_path, plume_temp, plume_pres)``.

    The atmospheric gas fills the full observer→source path, so its
    reference column uses ``pathlength``.  The plume gas occupies only the
    plume layer, so its reference column uses ``plume_thickness`` — this
    keeps the plume as a physically separate layer with its own temperature
    and (for the eventual SCD→concentration conversion) its own thickness.

    For :class:`LayerGeometry` these come directly from the geometry.  For
    emission/solar geometries — whose reference columns are handled
    differently (Phase 3b/4b) — nominal values are returned so the
    ParameterSet can still be constructed.
    """
    if isinstance(geometry, LayerGeometry):
        return (
            geometry.pathlength,      geometry.atm_temp,   geometry.atm_pres,
            geometry.plume_thickness, geometry.plume_temp, geometry.plume_pres,
        )
    # Placeholder for non-layer geometries (revisited in Phase 3b/4b)
    return (1.0, 288.0, 1013.0, 0.05, 288.0, 1013.0)


def _make_gas_param(
    species:      str,
    kind:         ParameterKind,
    init_scaling: float,
    temp:         float,
    pres:         float,
    pathlength:   float,
    sp_fn,
    continuum:    bool = False,
) -> Parameter:
    """
    Build a gas :class:`Parameter` under the scaling-factor convention.

    The parameter VALUE is a dimensionless scaling factor (actual_SCD /
    ref_SCD).  ``ref_column`` holds the reference SCD [molec/cm²], derived
    from the reference concentration via :func:`vmr_to_scd`.

    Bounds default to ``(0, +inf)`` — Beer-Lambert is linear, so any column
    amount is physical.  Explicit ``min``/``max`` in ``*DEFAULTS`` override
    this.  H2O is special: as a 2-D (T, VMR) LUT species, its scaling maps
    to an absolute VMR that must stay within the LUT VMR node range, so its
    bounds are ``(vmr_min / ref_vmr, vmr_max / ref_vmr)``.
    """
    ref_vmr = float(sp_fn(species, "conc", GAS_DEFAULTS, _fallback(GAS, "conc")))   # [ppmv]
    ref_scd = float(vmr_to_scd(ref_vmr, pathlength, temp=temp, pres=pres))
    sigma   = sp_fn(species, "sigma_prior", GAS_DEFAULTS, _fallback(GAS, "sigma_prior"))

    if continuum:
        # H2O scaling bound constrained by the LUT VMR range (2-D continuum
        # LUT in layer/emission geometry).
        lo = float(H2O_VMR_NODES[0])  / ref_vmr
        hi = float(H2O_VMR_NODES[-1]) / ref_vmr
        init = float(min(max(init_scaling, lo), hi))
    else:
        lo = float(sp_fn(species, "min", GAS_DEFAULTS, _fallback(GAS, "min")))
        hi = sp_fn(species, "max", GAS_DEFAULTS, _fallback(GAS, "max"))
        hi = math.inf if hi is None else float(hi)
        init = init_scaling

    return Parameter(
        name        = species,
        value       = float(init),
        vary        = True,
        bounds      = (lo, hi),
        kind        = kind,
        ref_column  = ref_scd,
        sigma_prior = float(sigma) if sigma is not None else None,
    )


def _observer_h2o_vmr(geometry, resolved_defaults: dict) -> float | None:
    """
    The ambient H2O VMR [ppmv] at the measured humidity (layer), or None.

    ``obs_rh`` at ``atm_temp`` and ``atm_pres`` (the measurements at the
    instrument).  None outside the layer geometry, without ``obs_rh``, or
    when ``*DEFAULTS H2O_conc`` is set, which wins.
    """
    if not isinstance(geometry, LayerGeometry) or geometry.obs_rh is None:
        return None
    if resolved_defaults.get("H2O", {}).get("conc") is not None:
        return None
    vmr = float(rh_to_vmr(geometry.obs_rh, pres=geometry.atm_pres, temp=geometry.atm_temp))
    return vmr if math.isfinite(vmr) else None


def build_parameter_set(
    window: FitWindowConfig,
    geometry: LayerGeometry | EmissionGeometry | SolarGeometry,
    retrieval: Retrieval,
    resolved_defaults: dict[str, dict],
    model: ModelConfig | None = None,
) -> ParameterSet:
    """
    Build a :class:`ParameterSet` for one fit window.

    ``model`` supplies the temperature-axis spacing (``plume_temp_step``) for
    the emission and solar plume axis, whose ends a fitted ``plume_temp`` is
    bounded by; the default spacing when ``None``.

    Parameter order matches the forward model convention:
        polynomial → atm gases → plume gases → aerosols → spectral → temperature

    Per-window flags override geometry-level flags where applicable.
    """
    params: list[Parameter] = []

    def _sp(species: str, field: str, standards: dict, fallback: object = None):
        return _species_param(species, field, {}, resolved_defaults, standards, fallback)

    # Layer: the humidity measured at the instrument gives the ambient H2O
    # reference VMR, unless *DEFAULTS H2O_conc sets it (DEFER-31).  Only the
    # reference (scaling = 1) moves; fitted columns do not.
    h2o_vmr = _observer_h2o_vmr(geometry, resolved_defaults)

    def _sp_atm(species: str, field: str, standards: dict, fallback: object = None):
        if h2o_vmr is not None and species == "H2O" and field == "conc":
            return h2o_vmr
        return _sp(species, field, standards, fallback)

    # ------------------------------------------------------------------
    # 1. Polynomial background
    # ------------------------------------------------------------------
    # Background polynomial carries the source × instrument continuum, whose
    # scale is set by the spectrum's native units (single-beam counts, radiance,
    # or transmittance).  It is therefore UNBOUNDED — bounding it would clamp it
    # to the wrong magnitude — and ``poly0`` is seeded per spectrum from the
    # measured continuum at fit time (see retrieval.run).  Normalising the
    # spectrum is not an option: it is invalid for radiance/transmittance modes.
    for i in range(window.polydeg + 1):
        params.append(Parameter(
            name       = f"poly{i}",
            value      = 1.0 if i == 0 else 0.0,
            vary       = True,
            bounds     = (float("-inf"), float("inf")),
            kind       = ParameterKind.POLYNOMIAL,
        ))

    # Reference conditions for SCD conversion (layer geometry only;
    # emission/solar reference columns are handled in Phase 3b/4b).
    (atm_path, atm_temp, atm_pres,
     plume_path, plume_temp, plume_pres) = _ref_conditions(geometry)

    # The 2-D (T, VMR) table is a per-window choice (window.continuum_gases),
    # geometry-agnostic; window.uses_2d resolves it per role (a dual gas's
    # plume part stays 1-D).  Every table includes RFM's continuum either way.

    # ------------------------------------------------------------------
    # 2. Atmospheric gases  (scaling factor around 1.0; full path)
    #
    # NOT for the emission geometry.  There the atmospheric column is carried
    # by the three AtmLayerLUTs: H2O by H2O_sc across all layers, everything
    # else fixed by the profile (bar the distal O3 term added in section 6).
    # `window.atm_gases` still selects which gases enter the RFM layer runs.
    # These parameters were previously built for emission and never read by
    # EmissionForwardModel — five of sixteen free parameters with identically
    # zero Jacobian columns, reporting the prior as if it were retrieved.
    # ------------------------------------------------------------------
    if not isinstance(geometry, EmissionGeometry):
        solar = isinstance(geometry, SolarGeometry)
        for species in window.atm_gases:
            # A dual gas (also a plume gas, 14b) is named {GAS}_atm here; its
            # reference column is the same ambient one, from the gas's defaults.
            # Solar has no 2-D (T, VMR) table: its continuum term lives in the
            # slant table, so the VMR-grid bounds do not apply.
            param = replace(_make_gas_param(
                species, kind=ParameterKind.GAS_ATM, init_scaling=1.0,
                temp=atm_temp, pres=atm_pres, pathlength=atm_path, sp_fn=_sp_atm,
                continuum=window.uses_2d(species, plume=False) and not solar,
            ), name=window.atm_name(species))
            if species in window.dual_gases and not aerosol_switch(
                    window.fit_dual_atm, retrieval.fit_dual_atm, species):
                param = replace(param, vary=False)      # held at the a priori
            params.append(param)

    # ------------------------------------------------------------------
    # 3. Plume gases  (scaling factor around 0.01; plume thickness only)
    # ------------------------------------------------------------------
    for species in window.plume_gases:
        params.append(_make_gas_param(
            species, kind=ParameterKind.GAS_PLUME, init_scaling=0.01,
            temp=plume_temp, pres=plume_pres, pathlength=plume_path, sp_fn=_sp,
            continuum=window.uses_2d(species, plume=True),
        ))

    # ------------------------------------------------------------------
    # 4. Plume aerosols
    #    - mass scaling: dimensionless, bounds (0, +inf)
    #    - r0_{SPECIES}: effective radius, bounds STRICTLY from LUT r0 nodes
    #    - wt_{SPECIES}: weight fraction (H2SO4 only), bounds from LUT wt nodes
    # ------------------------------------------------------------------
    for species in window.plume_aero:
        size = _sp(species, "size", AERO_DEFAULTS, _fallback(AEROSOL, "size"))
        sp   = _sp(species, "sigma_prior", AERO_DEFAULTS, _fallback(AEROSOL, "sigma_prior"))

        # Reference mass column [g/m²] = reference concentration [g/m³] ×
        # plume thickness [m].  Mirrors the gas ref_SCD convention so the
        # scaling factor (=1 at reference) maps to a fixed concentration.
        ref_conc = float(_sp(species, "conc", AERO_DEFAULTS, _fallback(AEROSOL, "conc")))   # [g/m³]
        ref_mass_col = ref_conc * plume_path * 1e3                     # [g/m²]

        # Mass column scaling factor — unbounded above, ≥ 0.  Starts at 1.0.
        params.append(Parameter(
            name        = species,
            value       = 1.0,
            vary        = True,
            bounds      = (0.0, math.inf),
            kind        = ParameterKind.AERO_PLUME,
            ref_column  = ref_mass_col,
            sigma_prior = float(sp) if sp is not None else None,
        ))

        # Effective radius — the LUT node range intersected with the species'
        # physical size range (`min_size`/`max_size`).
        #
        # The LUT span is a hard ceiling: outside it the query clamps, so a
        # fitted r0 beyond it is meaningless.  But the LUT span alone is too
        # permissive as a *fit* bound.  H2SO4's extinction goes grey once the
        # size parameter x = 2*pi*r/lambda >> 1 (r ~ 3-5 um in the TIR), and a
        # featureless continuum is degenerate with dt_dist and the background
        # polynomial.  Measured on 2019-09-11 with r0 free to 10 um: one
        # spectrum retrieved H2SO4 = 79.3 +- 51.5 with r0 railed at 10 and
        # dt_dist railed at +20 K, at an R2 (0.99829) BETTER than the series
        # median — a degeneracy the fit slides along, not a failed fit.
        # dt_dist hit its bound in 2/50 spectra with aerosols vs 0/50 without.
        r0_nodes = H2SO4_R0_NODES if species == H2SO4_AQ else AERO_R0_NODES
        r0_lo = max(float(r0_nodes[0]),
                    float(_sp(species, "min_size", AERO_DEFAULTS, r0_nodes[0])))
        r0_hi = min(float(r0_nodes[-1]),
                    float(_sp(species, "max_size", AERO_DEFAULTS, r0_nodes[-1])))
        if not r0_lo < r0_hi:
            raise ConfigError(
                f"{species}: min_size ({r0_lo}) must be below max_size "
                f"({r0_hi}) after intersecting with the LUT range "
                f"[{r0_nodes[0]:.3g}, {r0_nodes[-1]:.3g}] um"
            )
        r0_init = float(min(max(size, r0_lo), r0_hi))
        params.append(Parameter(
            name   = f"r0_{species}",
            value  = r0_init,
            vary   = aerosol_switch(window.fit_r0, retrieval.fit_r0,
                                    species),
            bounds = (r0_lo, r0_hi),
            kind   = ParameterKind.AERO_PLUME,
        ))

        # Composition (H2SO4 only) — the 2-D LUT always covers weight
        # fraction; this parameter is varied only if fit_wt.
        if species == H2SO4_AQ:
            wt_lo, wt_hi = float(H2SO4_WT_NODES[0]), float(H2SO4_WT_NODES[-1])
            wt_init = _sp(species, "comp", AERO_DEFAULTS, _fallback(AEROSOL, "comp"))
            wt_init = float(min(max(wt_init, wt_lo), wt_hi))
            params.append(Parameter(
                name   = f"wt_{species}",
                value  = wt_init,
                vary   = aerosol_switch(window.fit_wt,
                                        retrieval.fit_wt, species),
                bounds = (wt_lo, wt_hi),
                kind   = ParameterKind.AERO_PLUME,
            ))

    # ------------------------------------------------------------------
    # 5. Spectral / ILS parameters
    # ------------------------------------------------------------------
    def _ils(key: str) -> dict:
        return ILS_DEFAULTS[key]

    if retrieval.fit_fov:
        params.append(Parameter(
            name   = "fov",
            value  = retrieval.fov,
            vary   = True,
            bounds = (_ils("fov")["min"], _ils("fov")["max"]),
            kind   = ParameterKind.SPECTRAL,
        ))
    else:
        params.append(Parameter(
            name   = "fov",
            value  = retrieval.fov,
            vary   = False,
            bounds = (_ils("fov")["min"], _ils("fov")["max"]),
            kind   = ParameterKind.SPECTRAL,
        ))

    # Broad line-shape component (2026-11-23): parameters only when fitted;
    # a held value is read by the forward from the retrieval settings.
    for name, flag in (("broad_frac", retrieval.fit_broad_frac),
                       ("broad_width", retrieval.fit_broad_width)):
        if flag:
            lo, hi = _ils(name)["min"], _ils(name)["max"]
            params.append(Parameter(
                name   = name,
                value  = float(min(max(getattr(retrieval, name), lo), hi)),
                vary   = True,
                bounds = (lo, hi),
                kind   = ParameterKind.SPECTRAL,
            ))

    if retrieval.fit_max_opd:
        params.append(Parameter(
            name   = "max_opd",
            value  = retrieval.max_opd,
            vary   = True,
            bounds = (_ils("max_opd")["min"], _ils("max_opd")["max"]),
            kind   = ParameterKind.SPECTRAL,
        ))

    if retrieval.fit_shift:
        params.append(Parameter(
            name   = "shift",
            value  = retrieval.shift,
            vary   = True,
            bounds = (_ils("shift")["min"], _ils("shift")["max"]),
            kind   = ParameterKind.SPECTRAL,
        ))

    if retrieval.fit_offset:
        params.append(Parameter(
            name   = "offset",
            value  = retrieval.offset,
            vary   = True,
            bounds = (_ils("offset")["min"], _ils("offset")["max"]),
            kind   = ParameterKind.SPECTRAL,
        ))

    # ------------------------------------------------------------------
    # 6. Temperature parameters (geometry-specific)
    # ------------------------------------------------------------------
    def _td(key: str) -> dict:
        # Looked up on the module at call time, not bound at import, so that
        # standards.plume_temp_nodes_for (which also reads it at call time)
        # and the bounds here always see the same table.
        return standards.TEMP_DEFAULTS[key]

    # Resolve per-window overrides for temperature fit flags
    fit_plume_temp = (
        window.fit_plume_temp
        if window.fit_plume_temp is not None
        else getattr(geometry, "fit_plume_temp", False)
    )
    fit_atm_temp = (
        window.fit_atm_temp
        if window.fit_atm_temp is not None
        else getattr(geometry, "fit_atm_temp", False)
    )

    # Temperature parameters that INDEX a gas LUT (plume_temp, atm_temp,
    # plumeE_temp) get bounds STRICTLY from the LUT node range — no
    # extrapolation.  source_temp / dt_* do not index a LUT and keep their
    # TEMP_DEFAULTS bounds.
    plume_t_lo, plume_t_hi = PLUME_TEMP_RANGE
    atm_t_lo,   atm_t_hi   = ATM_TEMP_RANGE
    plume_step = model.plume_temp_step if model is not None else DEFAULT_PLUME_TEMP_STEP

    if isinstance(geometry, LayerGeometry):
        # Per-window override for model_plume_emission
        model_plume_emission = (
            window.model_plume_emission
            if window.model_plume_emission is not None
            else geometry.model_plume_emission
        )

        if window.plume_temp_from is not None:
            # Staged plume temperature: a FIXED plume_temp whose
            # value retrieval.run replaces per spectrum with the source window's
            # fit.  Fixed rather than absent so the forward reads it like any
            # other value and the results record the temperature actually used.
            # An inherited GEOMETRY.fit_plume_temp is overridden here; an explicit
            # per-window fit_plume_temp: True is refused by the validator.
            params.append(Parameter(
                name   = "plume_temp",
                value  = float(min(max(geometry.plume_temp, plume_t_lo), plume_t_hi)),
                vary   = False,
                bounds = (plume_t_lo, plume_t_hi),
                kind   = ParameterKind.TEMPERATURE,
            ))
        elif fit_plume_temp:
            params.append(Parameter(
                name   = "plume_temp",
                value  = float(min(max(geometry.plume_temp, plume_t_lo), plume_t_hi)),
                vary   = True,
                bounds = (plume_t_lo, plume_t_hi),
                kind   = ParameterKind.TEMPERATURE,
            ))
        logged_temp = getattr(geometry, "obs_log", None) is not None
        if window.atm_temp_from is not None or fit_atm_temp or logged_temp:
            # Staged ambient temperature, as plume_temp above: FIXED, its value
            # replaced per spectrum by retrieval.run with the source window's
            # fit; an inherited GEOMETRY.fit_atm_temp is overridden.  With
            # obs_log, held at the log's median here and set per spectrum to
            # the logged temperature (retrieval.run._logged_observer); without
            # one, a held atm_temp is the geometry's and needs no parameter.
            params.append(Parameter(
                name   = "atm_temp",
                value  = float(min(max(geometry.atm_temp, atm_t_lo), atm_t_hi)),
                vary   = window.atm_temp_from is None and bool(fit_atm_temp),
                bounds = (atm_t_lo, atm_t_hi),
                kind   = ParameterKind.TEMPERATURE,
            ))
        # plumeE_temp: separate free parameter controlling plume self-emission
        # level (Planck term + emission OD). Indexes the gas LUT, so bounds
        # come from the plume temperature node range.
        if model_plume_emission:
            params.append(Parameter(
                name   = "plumeE_temp",
                value  = float(min(max(geometry.plume_temp, plume_t_lo), plume_t_hi)),
                vary   = True,
                bounds = (plume_t_lo, plume_t_hi),
                kind   = ParameterKind.TEMPERATURE,
            ))
        if geometry.fit_source_temp:
            params.append(Parameter(
                name   = "source_temp",
                value  = geometry.source_temp,
                vary   = True,
                bounds = (_td("source_temp")["min"], _td("source_temp")["max"]),
                kind   = ParameterKind.TEMPERATURE,
            ))

    elif isinstance(geometry, EmissionGeometry):
        # H2O_sc: shared background-atmosphere H2O column scaling.  Indexes
        # the 1-D atmospheric-layer LUTs → strict bounds from H2O_SC_NODES.
        if geometry.h2o_scaling > 0:
            h2o_lo, h2o_hi = float(H2O_SC_NODES[0]), float(H2O_SC_NODES[-1])
            params.append(Parameter(
                name   = "H2O_sc",
                value  = float(min(max(1.0, h2o_lo), h2o_hi)),
                vary   = True,
                bounds = (h2o_lo, h2o_hi),
                kind   = ParameterKind.ATMOSPHERE,
            ))

        # Independent distal column scaling for gases whose absorption is
        # essentially stratospheric, so H2O_sc cannot reach it.  Applied
        # additively in OD space by EmissionForwardModel; see
        # standards.EMISSION_DISTAL_GASES for the measured justification.
        for species in window.atm_gases:
            if species not in EMISSION_DISTAL_GASES:
                continue
            lo, hi = DISTAL_GAS_SC_BOUNDS
            params.append(Parameter(
                name   = f"{species}_sc",
                value  = 1.0,
                vary   = True,
                bounds = (float(lo), float(hi)),
                kind   = ParameterKind.ATMOSPHERE,
            ))

        # Plume temperature, fitted DIRECTLY (no offset parameter).  It drives
        # absorption and emission together, so unlike a pure emission-level
        # offset it is not exactly degenerate with the plume column.  Bounds
        # sit about the ambient value already resolved into geometry.plume_temp.
        if geometry.fit_plume_temp:
            if geometry.plume_temp is None:
                raise ConfigError(
                    "GEOMETRY.fit_plume_temp is True but plume_temp is not set. "
                    "The fit bounds are defined relative to the a priori, so it "
                    "must be given explicitly (leaving it unset means 'ambient "
                    "from the profile', which is only resolved at reference-build "
                    "time and cannot be fitted)."
                )
            t_amb = float(geometry.plume_temp)
            spec  = _td("plume_temp")
            # The same axis the reference build uses, so the bounds are always
            # inside the table that will be queried.
            axis = plume_temp_nodes_for(geometry, step=plume_step)
            lo = max(t_amb - spec["below"], float(axis[0]))
            hi = min(t_amb + spec["above"], float(axis[-1]))
            params.append(Parameter(
                name   = "plume_temp",
                value  = t_amb,
                vary   = True,
                bounds = (lo, hi),
                kind   = ParameterKind.TEMPERATURE,
            ))
        # Proximal / distal layer temperature offsets (applied analytically
        # to each layer's effective emission temperature T_eff).  Always in the
        # set, held when not fitted: the forward reads a missing offset as 0,
        # so a configured value with fit_dt_* False was silently ignored
        # before 2026-12-01.  dt_prox_from holds dt_prox per spectrum (the
        # value is set in retrieval.run), so it is never varied with it.
        params.append(Parameter(
            name   = "dt_prox",
            value  = geometry.dt_prox,
            vary   = bool(geometry.fit_dt_prox) and geometry.dt_prox_from is None,
            bounds = (_td("dt_prox")["min"], _td("dt_prox")["max"]),
            kind   = ParameterKind.TEMPERATURE,
        ))
        params.append(Parameter(
            name   = "dt_dist",
            value  = geometry.dt_dist,
            vary   = bool(geometry.fit_dt_dist),
            bounds = (_td("dt_dist")["min"], _td("dt_dist")["max"]),
            kind   = ParameterKind.TEMPERATURE,
        ))

    # Solar line strength: an exponent on the solar line spectrum, i.e. a
    # scaling of its optical depth.  The solar
    # spectrum is always on; fitted by default, from solar_strength.
    if isinstance(geometry, SolarGeometry):
        params.append(Parameter(
            name   = "solar_strength",
            value  = float(geometry.solar_strength),
            vary   = bool(geometry.fit_solar_strength),
            bounds = SOLAR_STRENGTH_BOUNDS,
            kind   = ParameterKind.SPECTRAL,
        ))

    return ParameterSet(params)
