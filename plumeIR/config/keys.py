"""
The config key catalogue: one :class:`Key` per config key.

Everything plumeIR knows about a single config key lives here: its section,
type, unit, default (per geometry where they differ), limits or choices, the
geometries that read it or require it, whether it is a path, and its help text.
The parser converts values by the declared type (:mod:`.parser`), the
validator runs the per-key checks (:mod:`.validator`), the builder takes its
defaults (:mod:`.builder`), :mod:`.paths` resolves the path keys, and
the generated reference (:mod:`.keydoc`) takes its text
from it.  The config dataclasses (:mod:`.objects`) read their defaults through
:func:`default`.

Rules that involve more than one key stay as code in the validator
(``plume_temp_from``, ``atm_temp_from``, gases in both roles, one target per species, ratio
pairs, ``no_gas``).

Physics tables stay in :mod:`plumeIR.standards`: per-species priors
(``GAS_DEFAULTS``, ``AERO_DEFAULTS``), fit bounds (``ILS_DEFAULTS``,
``TEMP_DEFAULTS``), LUT node grids and ``BACKGROUND_VMR``.  The ``*DEFAULTS``
fields below override those tables, and their ``default`` is only the last
fallback for a species the table does not list.

Name patterns (keys whose name carries a species or parameter) are declared
once, in :data:`PATTERNS` and :data:`DEFAULTS_FIELDS`.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass, field
from types import MappingProxyType

from plumeIR.constants import (
    APOD_TYPES, CONTINUUM_GASES, POSSIBLE_AEROSOLS, POSSIBLE_GASES,
)
from plumeIR.regression import RATIO_REGRESSIONS as _RATIO_REGRESSIONS
from plumeIR.standards import (
    ATM_TEMP_RANGE, DEFAULT_ATM_TEMP_STEP, DEFAULT_PLUME_TEMP_STEP, PLUME_TEMP_RANGE,
)

LAYER, EMISSION, SOLAR = "layer", "emission", "solar"
#: Geometry names, in the order the documentation lists them.
GEOMETRIES: tuple[str, ...] = (LAYER, EMISSION, SOLAR)
ALL: frozenset[str] = frozenset(GEOMETRIES)

#: Value types a key may declare.  ``list`` is a comma-separated list of
#: names, ``window`` a ``start, stop`` pair of numbers, ``flags`` True, False
#: or a list of names (a switch for all, or only for those named); every
#: other type holds one value, and only ``list``, ``window`` and ``flags``
#: split on commas.
KEY_TYPES: tuple[str, ...] = ("bool", "int", "float", "str", "path", "list", "window",
                              "flags")

#: Sections in file order.  ``FIT`` stands for every ``*FITn`` and for
#: ``*PATH``, which is a fit window with a ``tracer``.
SECTIONS: tuple[str, ...] = ("DATA", "MODEL", "GEOMETRY", "PREPROCESS", "RETRIEVAL",
                             "DEFAULTS", "PLOT", "FIT")

#: Gases that can serve as ``path_tracer`` (layer): well mixed at a known
#: background, absent from volcanic plumes.  CH4 on its ν3 P-branch is the
#: precise one; N2O (2ν1, 2540-2600 cm⁻¹) a series-median check where CH4 is
#: itself a target (seeps, mud volcanoes, fires).  Measured 2026-11-15 on the
#: layer validation set (docs/CONFIG_GUIDE.md, section 3.1).
PATH_TRACERS: tuple[str, ...] = ("CH4", "N2O")

#: Section name and window label of the path window (layer): a fit window
#: whose only purpose is the path diagnostic, with a ``tracer`` and no
#: targets (developer, 2026-11-18).  Read like a ``*FITn`` section; left out
#: of the fit panels of the live display and the inspector.
PATH_SECTION: str = "PATH"

#: Regression methods for gas ratios (``plumeIR.regression``).  Re-exported by
#: ``objects``.
RATIO_REGRESSIONS = _RATIO_REGRESSIONS

#: Modes of a preprocessing product (``*PREPROCESS``): not measured, measured and written only, or
#: measured and applied to the spectra the windows fit.
PREPROCESS_MODES: tuple[str, ...] = ("off", "report", "apply")

@dataclass(frozen=True)
class Key:
    """
    One config key.

    Parameters
    ----------
    section : str
        One of :data:`SECTIONS`.
    name : str
        Key name as written in the file (the parser lower-cases names).
    type : str
        One of :data:`KEY_TYPES`.
    default : object
        Value when the key is absent or ``None``, unless ``geometry_defaults``
        names the geometry.
    help : str
        One-line description, for the generated reference and messages.
    unit : str or None
        Unit, written in square brackets after the help text.
    none : str or None
        What ``None`` (the default) means, when that is not obvious.
    low, high : float or None
        Numeric limits; ``low_open`` / ``high_open`` exclude the limit itself.
    choices : tuple or None
        Allowed values; for a ``list`` key, allowed items.
    ignore_case : bool
        Compare choices case-blind (the builder lower-cases the value).
    geometries : frozenset of str
        Geometries that read the key.  Elsewhere it is ignored with a warning.
    required : frozenset of str
        Geometries in which the key must be set.  In a ``*FITn`` section a
        required key is required of active windows only.
    geometry_defaults : mapping
        Per-geometry defaults that replace ``default``.
    must_exist : str or None
        ``'file'`` or ``'path'``: the value must exist on disk.
    rfm_atm : bool
        An RFM atmosphere profile, also looked for in ``<rfm_dir>/atm``.
    expect : str or None
        Wording of the expected value in error messages, replacing the one
        derived from the type and limits.
    item : str
        What a ``list`` key's items are, for error messages.
    inert : str or None
        Set when the key is read and checked but nothing acts on it in this
        version: why, for the reference.
    keywords : tuple of str
        For a ``path`` key: words that are values in their own right, not
        file names (compared case-blind, never resolved or checked on disk).
    """
    section: str
    name: str
    type: str
    default: object = None
    help: str = ""
    unit: str | None = None
    none: str | None = None
    low: float | None = None
    high: float | None = None
    low_open: bool = False
    high_open: bool = False
    choices: tuple | None = None
    ignore_case: bool = False
    geometries: frozenset[str] = ALL
    required: frozenset[str] = frozenset()
    geometry_defaults: Mapping[str, object] = field(default_factory=dict)
    must_exist: str | None = None
    rfm_atm: bool = False
    expect: str | None = None
    item: str = "name"
    inert: str | None = None
    keywords: tuple[str, ...] = ()

    def is_keyword(self, value: object) -> bool:
        """Whether ``value`` is one of :attr:`keywords` (case-blind)."""
        return (isinstance(value, str)
                and value.strip().lower() in {k.lower() for k in self.keywords})

    def __post_init__(self) -> None:
        if self.type not in KEY_TYPES:
            raise ValueError(f"{self.section}.{self.name}: unknown type {self.type!r}")
        if self.section not in SECTIONS:
            raise ValueError(f"{self.name}: unknown section {self.section!r}")
        object.__setattr__(self, "geometry_defaults",
                           MappingProxyType(dict(self.geometry_defaults)))

    @property
    def is_path(self) -> bool:
        """Whether the value is a file-system path."""
        return self.type == "path"

    def default_for(self, geometry: str | None = None) -> object:
        """Default value in ``geometry`` (``None``: the general default)."""
        if geometry is not None and geometry in self.geometry_defaults:
            return self.geometry_defaults[geometry]
        return self.default

    def used_in(self, geometry: str) -> bool:
        """Whether ``geometry`` reads this key."""
        return geometry in self.geometries

    def geometry_note(self) -> str:
        """``'layer only'``, ``'emission and solar'``, or ``''`` for all."""
        if self.geometries == ALL:
            return ""
        names = [g for g in GEOMETRIES if g in self.geometries]
        return f"{names[0]} only" if len(names) == 1 else " and ".join(names)

    def limits_text(self) -> str:
        """The allowed values in words, e.g. ``'in (0, 90]'``, or ``''``."""
        if self.choices is not None:
            shown = ", ".join(str(c) for c in self.choices)
            return f"one of {shown}" if len(self.choices) <= 12 else ""
        if self.low is not None and self.high is not None:
            left = "(" if self.low_open else "["
            right = ")" if self.high_open else "]"
            return f"in {left}{self.low:g}, {self.high:g}{right}"
        if self.low is not None:
            if self.low == 0 and self.low_open:
                return "> 0"
            return f"{'>' if self.low_open else '>='} {self.low:g}"
        if self.high is not None:
            return f"{'<' if self.high_open else '<='} {self.high:g}"
        return ""

    def expectation(self, name: str = "") -> str:
        """What a valid value is, for error messages (``{name}`` filled in)."""
        if self.expect is not None:
            return self.expect.format(name=name)
        noun = {"bool": "True or False", "int": "an integer", "float": "a number",
                "str": "a string", "path": "a path string",
                "list": f"a list of {self.item} names",
                "flags": f"True, False or a list of {self.item} names",
                "window": "wn_start, wn_stop"}[self.type]
        if self.type in ("int", "float") and self.low == 0 and self.low_open \
                and self.high is None:
            return f"a positive {'integer' if self.type == 'int' else 'number'}"
        limits = self.limits_text()
        return f"{noun} {limits}" if limits else noun

@dataclass(frozen=True)
class KeyPattern:
    """
    A family of keys ``<prefix><name>``, all with the value spec ``key``.

    Parameters
    ----------
    prefix : str
        Lower-case prefix, e.g. ``'sigma_prior_'``.
    key : Key
        Value specification; its ``name`` is the pattern as documented, e.g.
        ``'sigma_prior_<param>'``.
    names : tuple of str or None
        Allowed ``<name>`` parts (matched case-blind); ``None``: any name, the
        builder checks it.
    name_kind : str
        What ``<name>`` is, for error messages.
    """
    prefix: str
    key: Key
    names: tuple[str, ...] | None = None
    name_kind: str = "name"

    def match(self, key: str) -> str | None:
        """The ``<name>`` part of ``key``, or ``None`` if it does not match."""
        lowered = key.lower()
        if lowered.startswith(self.prefix) and len(lowered) > len(self.prefix):
            return key[len(self.prefix):]
        return None

    def canonical(self, name: str) -> str | None:
        """The registry spelling of ``name``, or ``None`` if not allowed."""
        if self.names is None:
            return name
        return {n.lower(): n for n in self.names}.get(name.lower())

def _keys(*keys: Key) -> Mapping[tuple[str, str], Key]:
    table: dict[tuple[str, str], Key] = {}
    for k in keys:
        if (k.section, k.name) in table:
            raise ValueError(f"duplicate key {k.section}.{k.name}")
        table[(k.section, k.name)] = k
    return MappingProxyType(table)

_POSITIVE = dict(low=0.0, low_open=True)
#: Read and checked, but nothing acts on it in v3.0 (developer, 2026-11-12:
#: kept for the planned proximal-layer prior).
_GEO_LAYER = frozenset({LAYER})
_GEO_EMISSION = frozenset({EMISSION})
_GEO_SOLAR = frozenset({SOLAR})
_GEO_EM_SOLAR = frozenset({EMISSION, SOLAR})

# =============================================================================
# The catalogue
# =============================================================================

#: Every config key, by ``(section, name)``, in file order.
KEYS: Mapping[tuple[str, str], Key] = _keys(

    # --- *DATA ---------------------------------------------------------------
    Key("DATA", "data_dir", "path", required=ALL,
        help="Directory containing the spectral data files"),
    Key("DATA", "filter_files", "bool", False,
        help="Filter files by name with filter_string"),
    Key("DATA", "filter_string", "str", None, none="keep all",
        help="Only keep files whose name contains this string"),
    Key("DATA", "filter_ext", "str", None, none="all extensions",
        help="Only keep files with this extension (e.g. 0, spc)"),
    Key("DATA", "max_spec", "int", None, none="all", low=0.0, low_open=True,
        help="Maximum number of spectra to process (the earliest by acquisition time)"),
    # Time.  The files carry
    # the acquisition computer's clock (MIDAC) or UTC (Bruker OPUS).
    Key("DATA", "utc_offset", "float", None, unit="hours", low=-14.0, high=14.0,
        none="the zone the files state (UTC for Bruker OPUS); unknown for MIDAC, "
             "whose times are then reported as recorded",
        help="UTC offset of the times as written in the files: for MIDAC the "
             "offset of the acquisition computer's clock (e.g. 1 for a laptop "
             "on UK summer time), whatever the site's own time zone; Bruker "
             "OPUS writes UTC, so 0. Overrides the files. Required for solar "
             "unless elev is set"),
    Key("DATA", "clock_offset_s", "float", 0.0, unit="s",
        help="Correction for a computer clock that has drifted from true time, "
             "added after the time-zone conversion: time_utc = recorded - "
             "utc_offset + clock_offset_s"),

    # --- *MODEL --------------------------------------------------------------
    # RFM and HITRAN are located by RFMwrapper's own configuration
    # (python -m rfmwrapper configure); the mieEODG ARIA database is the one
    # bundled with mieEODG.  Neither is a plumeIR key.
    Key("MODEL", "nperwn", "float", 25.0, unit="points per cm⁻¹", **_POSITIVE,
        help="Model spectral sampling"),
    Key("MODEL", "model_padding", "float", 50.0, unit="cm⁻¹", **_POSITIVE,
        help="Padding added to each side of the fit window for ILS convolution"),
    Key("MODEL", "cache_dir", "path", None, none="~/.plumeIR/cache/",
        help="Directory for caching pre-computed references"),
    # Node spacing of the gas tables' temperature axes (developer,
    # 2026-11-21): interpolation error goes as its square.
    Key("MODEL", "plume_temp_step", "float", DEFAULT_PLUME_TEMP_STEP, unit="K",
        low=0.0, low_open=True, high=PLUME_TEMP_RANGE[1] - PLUME_TEMP_RANGE[0],
        help="Largest temperature spacing between the nodes of the plume gas "
             "tables (interpolation error goes as its square; a finer axis "
             "costs build time and disk, not fit time)"),
    Key("MODEL", "atm_temp_step", "float", DEFAULT_ATM_TEMP_STEP, unit="K",
        low=0.0, low_open=True, high=ATM_TEMP_RANGE[1] - ATM_TEMP_RANGE[0],
        help="Largest temperature spacing between the nodes of the ambient gas "
             "tables (layer geometry)"),

    # --- *GEOMETRY, shared ---------------------------------------------------
    Key("GEOMETRY", "type", "str", required=ALL, choices=GEOMETRIES,
        ignore_case=True, help="Measurement geometry"),
    Key("GEOMETRY", "plume_thickness", "float", None, unit="km", **_POSITIVE,
        required=_GEO_EMISSION, geometry_defaults={LAYER: 0.05},
        none="no plume (solar)",
        help="Thickness of the plume layer"),
    Key("GEOMETRY", "plume_temp", "float", None, unit="K", **_POSITIVE,
        required=_GEO_LAYER,
        none="ambient at plume_height, from the atmosphere profile (emission, solar)",
        help="Plume temperature, plume_temp (a priori when fitted)"),
    # Measurements at the observer (DEFER-31, 2026-12-16): ground truth, used
    # in every geometry for what applies; never silently dropped.
    Key("GEOMETRY", "obs_temp", "float", None, unit="K", **_POSITIVE,
        none="layer: required (or a temp column in obs_log); emission and "
             "solar: the profile's",
        help="Air temperature measured at the observer, at the time of "
             "measurement. Layer: the ambient path's temperature (the "
             "parameter atm_temp is held at it, or fitted from it). Emission "
             "and solar: the profile's temperature at obs_height, the offset "
             "tapering to none 2 km above it over a sounding, to the "
             "tropopause over the climatology alone"),
    Key("GEOMETRY", "obs_pres", "float", None, unit="hPa", **_POSITIVE,
        none="layer: required (or a pres column in obs_log); emission and "
             "solar: the profile's",
        help="Air pressure measured at the observer, at the time of "
             "measurement. Layer: the ambient path's pressure, at which the "
             "gas tables are built, and plume_pres unless set. Emission and "
             "solar: the whole profile's pressures are scaled to it at "
             "obs_height; solar: also the Xgas dry-air column"),
    Key("GEOMETRY", "obs_rh", "float", None, unit="%", low=0.0, high=100.0,
        low_open=True, none="layer: H2O_conc, no H2O background on the ratio "
             "panels; emission and solar: the profile's",
        help="Relative humidity over water measured at the observer, at the "
             "time of measurement. Layer: the ambient H2O reference column "
             "(unless *DEFAULTS H2O_conc is set) and the H2O background on the "
             "ratio panels. Emission and solar: the profile's H2O at "
             "obs_height, the scaling tapering to none 2 km above it"),
    Key("GEOMETRY", "obs_log", "path", None, must_exist="file",
        none="the single obs_temp, obs_pres, obs_rh",
        help="CSV of readings at the observer that change over the series: a "
             "time column (in the spectra's clock, no time zone) and any of "
             "temp [K], pres [hPa], rh [%]. Interpolated to each spectrum "
             "(none may lie outside the log); what is built once per series "
             "uses the log's median. A quantity in the log may not also be "
             "given as a single value; not with dt_prox_from"),

    # --- *GEOMETRY, layer ----------------------------------------------------
    Key("GEOMETRY", "pathlength", "float", unit="km", **_POSITIVE,
        geometries=_GEO_LAYER, required=_GEO_LAYER,
        help="Total geometric path length through plume and atmosphere"),
    # atm_temp / atm_pres left the config 2026-12-16 (DEFER-31): the layer
    # reads the measurements obs_temp / obs_pres; old configs are migrated
    # (parser.RENAMED_KEYS).  Internally the names stay: atm_temp is the
    # path-temperature parameter, atm_pres the gas tables' pressure.
    Key("GEOMETRY", "plume_pres", "float", None, unit="hPa", **_POSITIVE,
        geometries=_GEO_LAYER, none="obs_pres (or the obs_log median)",
        help="Plume gas pressure"),
    Key("GEOMETRY", "path_tracer", "str", None, choices=PATH_TRACERS,
        geometries=_GEO_LAYER, none="no path diagnostic",
        help="Deprecated (use a *PATH section with tracer): well-mixed ambient "
             "gas whose fitted column checks pathlength in every window that "
             "fits it (a diagnostic; it changes no fit)"),
    # fit_plume_temp: layer and emission (renamed 2026-11-19 from layer
    # fit_gas_temp and emission fit_tplume; parser.RENAMED_KEYS)
    Key("GEOMETRY", "fit_plume_temp", "bool", False,
        geometries=frozenset({LAYER, EMISSION}),
        help="Fit the plume temperature (plume_temp); emission needs an explicit "
             "plume_temp, since its bounds sit about the a priori"),
    Key("GEOMETRY", "fit_atm_temp", "bool", False, geometries=_GEO_LAYER,
        help="Fit the path temperature (the parameter atm_temp), starting from "
             "obs_temp; held at obs_temp when False"),
    Key("GEOMETRY", "model_plume_emission", "bool", False, geometries=_GEO_LAYER,
        help="Model thermal emission from the hot plume gas, at its own "
             "temperature plumeE_temp (TIR windows only)"),
    Key("GEOMETRY", "fit_source_temp", "bool", False, geometries=_GEO_LAYER,
        help="Fit the background source temperature"),
    Key("GEOMETRY", "source_temp", "float", 1500.0, unit="K", **_POSITIVE,
        geometries=_GEO_LAYER, help="A priori source temperature"),
    Key("GEOMETRY", "no_gas", "bool", False, geometries=_GEO_LAYER,
        help="No-gas reference spectrum: not available in v3.0, must be False"),

    # --- *PREPROCESS: what is done to the spectra before the fits -----------
    # (moved from *GEOMETRY 2026-11-15; the old place is still read, with a
    # warning: parser.migrate_moved_keys)
    Key("PREPROCESS", "subtract_self", "bool", None,
        geometries=frozenset({LAYER, EMISSION}),
        geometry_defaults={LAYER: False, EMISSION: True},
        help="Subtract the instrument self-emission spectrum before fitting"),
    Key("PREPROCESS", "self_file", "path", None, geometries=_GEO_LAYER,
        must_exist="file", none="find '*self*' files in the data directory",
        help="Self-emission spectrum"),
    Key("PREPROCESS", "background", "str", "report", choices=PREPROCESS_MODES,
        ignore_case=True, geometries=_GEO_LAYER,
        help="Additive background from the opaque bands (self-emission scale "
             "and zero level): off, report (measured and written), or apply "
             "(subtracted instead of the self spectrum, unclipped)"),
    Key("PREPROCESS", "registration", "str", "report", choices=PREPROCESS_MODES,
        ignore_case=True, geometries=frozenset({LAYER, EMISSION}),
        help="Wavenumber shift and scale by cross-correlation with a model "
             "spectrum: off, report (measured and written), or apply (the "
             "wavenumber axis corrected before the fits, per spectrum; "
             "shift still fitted)"),
    Key("PREPROCESS", "min_sun_fraction", "float", 0.2, low=0.0, high=1.0,
        geometries=_GEO_SOLAR,
        help="Spectra whose sun fraction (98th percentile of the single beam "
             "over 1750-3000 cm-1, or over >= 4000 cm-1 for a NIR window, "
             "against the full-sun level) is below this in any range the "
             "windows use are skipped, or only flagged with full_sun : "
             "trailing: a sun mostly outside the field of view, or cloud. 0 "
             "keeps every spectrum. Below 0.2 the fits break down (2021-08-12 "
             "data)"),
    Key("PREPROCESS", "full_sun", "str", "series", choices=("series", "trailing"),
        ignore_case=True, geometries=_GEO_SOLAR,
        help="What the full-sun level (the 95th percentile of the spectra's "
             "levels) is taken over: series, or trailing, the full_sun_window "
             "minutes up to each spectrum, which needs no later spectra"),
    Key("PREPROCESS", "full_sun_window", "float", 60.0, unit="min", low=0.0, low_open=True,
        geometries=_GEO_SOLAR, help="full_sun : trailing: length of the window"),
    Key("PREPROCESS", "full_sun_warmup", "int", 10, low=0, geometries=_GEO_SOLAR,
        help="full_sun : trailing: a sun fraction resting on this many spectra "
             "or fewer is marked provisional"),
    Key("PREPROCESS", "reference_spectra", "int", 10, low=1, geometries=_GEO_LAYER,
        help="Number of first spectra whose median top hull is the reference "
             "for the relative scale and temperature (taken from the start of "
             "the series, so it also works in real time)"),

    # --- *GEOMETRY, emission and solar ---------------------------------------
    Key("GEOMETRY", "plume_height", "float", None, unit="km", **_POSITIVE,
        geometries=_GEO_EM_SOLAR, required=_GEO_EMISSION,
        none="no plume (solar)",
        help="Height of the plume centre above sea level"),
    Key("GEOMETRY", "elev", "float", None, unit="degrees", low=0.0, high=90.0,
        low_open=True, geometries=_GEO_EM_SOLAR, required=_GEO_EMISSION,
        none="solar: the sun's true elevation from the ephemeris, per spectrum",
        help="Elevation angle of the line of sight above the horizon "
             "(emission); solar: a fixed true solar elevation for every "
             "spectrum, overriding the ephemeris (synthetic data, files "
             "without usable times)"),
    Key("GEOMETRY", "obs_height", "float", None, unit="km", **_POSITIVE,
        required=_GEO_EM_SOLAR, none="not recorded (layer)",
        help="Observer altitude above sea level (layer: recorded in summary.txt)"),
    Key("GEOMETRY", "atm_path", "path", geometries=_GEO_EM_SOLAR,
        required=_GEO_EM_SOLAR, must_exist="file", rfm_atm=True,
        help="RFM-format atmosphere profile (a bare name is also looked for "
             "in RFM's atm directory); with a sounding or observer "
             "measurements, the climatology they adjust"),
    Key("GEOMETRY", "sounding", "path", None, geometries=_GEO_EM_SOLAR,
        must_exist="file", rfm_atm=True, keywords=("auto",),
        none="atm_path as it is (moved to obs_temp, obs_pres, obs_rh where given)",
        help="Merge a radiosonde sounding into atm_path: a sounding file "
             "(University of Wyoming CSV or text list), or auto (download the "
             "sounding nearest lat/lon and the series' median time). The "
             "observer measurements then adjust the merged profile. Heights "
             "are rebuilt hydrostatically; the profile built is written to the "
             "cache and recorded in summary.txt"),
    Key("GEOMETRY", "sounding_max_km", "float", 300.0, unit="km",
        low=0.0, low_open=True, geometries=_GEO_EM_SOLAR,
        help="sounding auto: farthest station accepted"),
    Key("GEOMETRY", "sounding_max_hours", "float", 12.0, unit="h",
        low=0.0, low_open=True, geometries=_GEO_EM_SOLAR,
        help="sounding auto: farthest launch time from the series' median "
             "time accepted"),

    # --- *GEOMETRY, solar ------------------------------------------------
    Key("GEOMETRY", "lat", "float", None, unit="degrees", low=-90.0, high=90.0,
        none="solar: required unless elev is set; emission: required with a "
             "sounding or observer measurements; layer: not recorded",
        help="Site latitude, north positive (layer: recorded in summary.txt)"),
    Key("GEOMETRY", "lon", "float", None, unit="degrees", low=-180.0, high=180.0,
        none="solar: required unless elev is set; emission: required with "
             "sounding auto; layer: not recorded",
        help="Site longitude, east positive (layer: recorded in summary.txt)"),
    Key("GEOMETRY", "slant_path", "str", "ray_traced",
        choices=("ray_traced", "plane_parallel"), ignore_case=True,
        geometries=_GEO_SOLAR,
        help="Slant path through the atmosphere: ray_traced (spherical "
             "shells with refraction, RFM's upward ray) or plane_parallel "
             "(the vertical path times 1/sin(elevation), for comparison; "
             "0.2-1% off at 20-40 degrees, more below)"),
    Key("GEOMETRY", "solar_strength", "float", 1.0, low=0.0, high=3.0,
        geometries=_GEO_SOLAR,
        help="Strength of the solar lines: an exponent on the solar "
             "spectrum (a scaling of its optical depth), for an atlas whose "
             "lines are deeper or shallower than this instrument sees them "
             "(e.g. a disk-centre atlas against a full-disk view). The solar "
             "spectrum itself is always on in solar fits"),
    Key("GEOMETRY", "fit_solar_strength", "bool", True, geometries=_GEO_SOLAR,
        help="Fit solar_strength per spectrum, starting from solar_strength "
             "(measured 0.80-0.82 in the SO2 and N2O windows, 0.97 in the "
             "HCl window)"),
    Key("GEOMETRY", "solar_shift", "float", 0.0, unit="cm-1", geometries=_GEO_SOLAR,
        help="Wavenumber shift added to the solar spectrum before it is put "
             "on the model grid (exact, on the atlas's own sampling): the "
             "atlas's offset from the telluric scale, which the fitted shift "
             "cannot take since it moves both"),
    Key("GEOMETRY", "min_elev", "float", 10.0, unit="degrees", low=0.0, high=90.0,
        low_open=True, high_open=True, geometries=_GEO_SOLAR,
        help="Spectra with a lower true solar elevation are skipped (counted "
             "in the log): below ~10 degrees one profile no longer represents "
             "the path"),
    Key("GEOMETRY", "tracking", "str", "manual", choices=("manual", "active"),
        ignore_case=True, geometries=_GEO_SOLAR,
        help="How the sun was followed: manual (the disk is often partly cut "
             "off; the elevation uncertainty is estimated per spectrum from "
             "its signal level) or active (a sun tracker; pointing_error)"),
    Key("GEOMETRY", "pointing_error", "float", 0.01, unit="degrees", low=0.0,
        geometries=_GEO_SOLAR,
        help="1-sigma pointing error of an active sun tracker"),

    # --- *GEOMETRY, emission -------------------------------------------------
    Key("GEOMETRY", "fit_dt_prox", "bool", True, geometries=_GEO_EMISSION,
        help="Fit the proximal layer temperature offset"),
    Key("GEOMETRY", "dt_prox", "float", 0.0, unit="K", geometries=_GEO_EMISSION,
        help="A priori proximal layer temperature offset (held at it when "
             "fit_dt_prox is False)"),
    Key("GEOMETRY", "dt_prox_from", "str", None, choices=("opaque_bt",),
        ignore_case=True, geometries=_GEO_EMISSION, none="dt_prox as configured",
        help="Hold dt_prox per spectrum from a measurement: opaque_bt, the "
             "spectrum's opaque-band brightness temperature (the air at the "
             "instrument) minus the profile's temperature at obs_height "
             "(with obs_temp, the remainder after the thermometer). "
             "Needs the CO2 band below 700 cm-1 or the H2O band at "
             "1450-1550 cm-1 in the spectra; not with fit_dt_prox : True, "
             "not with obs_log"),
    Key("GEOMETRY", "fit_dt_dist", "bool", True, geometries=_GEO_EMISSION,
        help="Fit the distal layer temperature offset (held at dt_dist when False)"),
    Key("GEOMETRY", "dt_dist", "float", 0.0, unit="K", geometries=_GEO_EMISSION,
        help="A priori distal layer temperature offset"),
    Key("GEOMETRY", "h2o_scaling", "int", 3, choices=(0, 1, 2, 3),
        geometries=_GEO_EMISSION,
        help="Number of atmospheric layers the shared H2O_sc parameter scales (0 disables it)"),
    Key("GEOMETRY", "model_aero_scattering", "bool", False, geometries=_GEO_EMISSION,
        help="Add the aerosol single-scattering source term to the plume"),
    Key("GEOMETRY", "fit_difference", "bool", False, geometries=_GEO_EMISSION,
        help="Fit plume minus clear sky (not supported in v3.0)"),
    Key("GEOMETRY", "use_bbt", "bool", False, geometries=_GEO_EMISSION,
        help="Convert spectra to brightness temperature before fitting"),
    Key("GEOMETRY", "bb_drift", "bool", True, geometries=_GEO_EMISSION,
        help="Correct for blackbody reference drift over time"),
    Key("GEOMETRY", "clear_drift", "bool", True, geometries=_GEO_EMISSION,
        help="Correct for clear-sky reference drift over time"),

        # --- *RETRIEVAL ----------------------------------------------------------
    Key("RETRIEVAL", "retrieval_method", "str", "nlls", choices=("nlls", "oe"),
        ignore_case=True,
        help="Retrieval backend: nlls (non-linear least squares) or oe (optimal estimation)"),
    Key("RETRIEVAL", "use_bounds", "bool", True,
        help="Apply parameter bounds during optimisation"),
    Key("RETRIEVAL", "update_params", "bool", False,
        help="Seed each fit with the previous spectrum's result (serial runs only)"),
    Key("RETRIEVAL", "fit_r0", "flags", True, choices=tuple(POSSIBLE_AEROSOLS),
        item="aerosol",
        help="Fit the aerosol effective radius (r0_SPECIES): True, False, or the "
             "aerosols whose size is fitted (the others held)"),
    Key("RETRIEVAL", "fit_wt", "flags", False,
        choices=tuple(POSSIBLE_AEROSOLS), item="aerosol",
        help="Fit the aerosol composition (wt_SPECIES, H2SO4_aq only): True, False, "
             "or the aerosols whose composition is fitted"),
    # Dual gases (a gas both ambient and in the plume): whether the ambient
    # part {GAS}_atm is fitted.  Layer: fitted, as since M3b; solar: held at
    # the a priori profile, because an equilibrated plume is spectrally almost
    # ambient.
    Key("RETRIEVAL", "fit_dual_atm", "flags", True, choices=tuple(POSSIBLE_GASES),
        item="gas", geometries=frozenset({LAYER, SOLAR}),
        geometry_defaults={SOLAR: False},
        help="Fit the ambient part (GAS_atm) of a gas listed both in atm_gases "
             "and plume_gases: True, False (held at the a priori), or the "
             "gases whose ambient part is fitted"),
    # Two-stage fit (2026-12-01): a free fov can
    # trap the solver far from the answer by widening lines instead of
    # lowering columns (synthetic solar: R² 0.60 at a 6° elevation error,
    # 1.000000 with fov held).  Default to be set by the layer and emission
    # records.
    Key("RETRIEVAL", "stage_fov", "bool", False, geometry_defaults={SOLAR: True},
        help="Fit in two stages when fov is fitted: first with fov held at its "
             "starting value, then everything from that solution with fov free "
             "(guards against fov running away from a poor start; on by "
             "default for solar, where the SO2 window needs it, off elsewhere, "
             "where it costs 3-10x for no gain)"),
    Key("RETRIEVAL", "fit_fov", "bool", True,
        help="Fit the instrument field of view"),
    # Start 0.04 (2026-12-01): fitted values are
    # 0.045-0.065 on the MIDACs; from 0.021 the layer SO2 window put 18 of
    # 418 spectra on its worse fov branch, from 0.04 none, and a solar fit
    # from the sun's 0.0092 ran away.  Emission (Bruker, ~0.065) keeps its own.
    Key("RETRIEVAL", "fov", "float", 0.02, unit="rad", low=0.0, high=1.0,
        low_open=True, high_open=True,
        geometry_defaults={LAYER: 0.04, SOLAR: 0.04},
        help="Field of view: the starting value when fit_fov is True, the "
             "value used when it is False"),
    # Broad line-shape component (2026-11-23): off unless broad_frac > 0 or
    # fitted.  Fit once on a good subset of an instrument, then hold.
    Key("RETRIEVAL", "fit_broad_frac", "bool", False,
        help="Fit the fraction of the line shape in a second, broader Gaussian "
             "component (an instrument whose line shape a uniform FOV cannot "
             "describe, e.g. scattering optics)"),
    Key("RETRIEVAL", "broad_frac", "float", 0.0, low=0.0, high=1.0,
        help="Fraction of the line shape in the broad component (0: off; the a "
             "priori when fitted)"),
    Key("RETRIEVAL", "fit_broad_width", "bool", False,
        help="Fit the width of the broad line-shape component"),
    Key("RETRIEVAL", "broad_width", "float", 0.5, unit="cm⁻¹", low=0.0, low_open=True,
        help="Standard deviation of the broad line-shape component's Gaussian"),
    Key("RETRIEVAL", "fit_max_opd", "bool", False,
        help="Fit the maximum optical path difference"),
    Key("RETRIEVAL", "max_opd", "float", 1.8, unit="cm", **_POSITIVE,
        none="read from the data files; 1.8 where they do not record it",
        help="Maximum optical path difference"),
    Key("RETRIEVAL", "apod_type", "str", "NB medium", choices=tuple(APOD_TYPES),
        none="read from the data files; NB medium where they do not record it",
        help="ILS apodization function"),
    Key("RETRIEVAL", "fit_shift", "bool", True,
        help="Fit the wavenumber shift"),
    Key("RETRIEVAL", "shift", "float", 0.0, unit="cm⁻¹",
        help="A priori wavenumber shift"),
    Key("RETRIEVAL", "fit_offset", "bool", False,
        help="Fit an additive spectral offset"),
    Key("RETRIEVAL", "offset", "float", 0.0,
        help="A priori spectral offset"),

    # --- *PLOT ---------------------------------------------------------------
    Key("PLOT", "ratios", "list", None, item="ratio", none="no ratios",
        help="Species ratios y:x, e.g. HCl:SO2, CO2:SO2 (targets of active windows)"),
    Key("PLOT", "scroll", "int", 200, low=3.0,
        expect="an integer of at least 3 (a regression needs three points)",
        help="Number of latest spectra highlighted and regressed while a run is live"),
    Key("PLOT", "regression", "str", "odr", choices=RATIO_REGRESSIONS,
        ignore_case=True, help="Ratio regression: odr (orthogonal distance regression, "
             "weighted by both columns' fit errors, solved by York et al. 2004), siegel "
             "(Siegel repeated medians) or theil (Theil-Sen)"),
    Key("PLOT", "color_by", "str", None, none="one colour for every spectrum",
        help="Colour of the points on the ratio plots: a target (e.g. N2O, plume_temp), any "
             "window's parameter or fit quality (FIT3_atm_temp, FIT1_R2), time, sun_fraction "
             "(solar), tracer (layer: the path from *PATH; solar: XN2O), plume (the SO2 column, "
             "else the first target's) or species (the y species' own colour)"),

    # --- *FITn ---------------------------------------------------------------
    Key("FIT", "fit", "bool", False,
        help="Include this window in the analysis"),
    Key("FIT", "fit_window", "window", unit="cm⁻¹", required=ALL,
        help="Spectral fit window: wn_start, wn_stop"),
    Key("FIT", "atm_gases", "list", None, choices=tuple(POSSIBLE_GASES),
        item="species", none="none",
        help="Atmospheric gases. A gas also in plume_gases is fitted twice (layer only): "
             "ambient part GAS_atm over pathlength at atm_temp, plume part GAS"),
    Key("FIT", "plume_gases", "list", None, choices=tuple(POSSIBLE_GASES),
        item="species", none="none",
        help="Plume gases. A gas also in atm_gases keeps its name for the plume part "
             "(targets, ratios) and gets GAS_atm for the ambient part (layer only)"),
    Key("FIT", "plume_aero", "list", None, choices=tuple(POSSIBLE_AEROSOLS),
        item="species", none="no aerosols",
        help="Plume aerosols"),
    Key("FIT", "targets", "list", None, item="name", none="none",
        help="Species and parameters reported as primary outputs (a species in one window only)"),
    Key("FIT", "polydeg", "int", 3, low=0.0, expect="a non-negative integer",
        help="Degree of the multiplicative background polynomial (polydeg + 1 "
             "coefficients; in v2 it was the coefficient count, so v2's 3 is v3's 2)"),
    Key("FIT", "continuum", "list", None, choices=tuple(CONTINUUM_GASES),
        item="continuum gas", none="continuum scaled linearly with the column",
        help="Gases whose continuum follows VMR on a 2-D (T, VMR) table (e.g. H2O). "
             "Every table includes RFM's continuum. For a gas in both roles, the "
             "ambient part only"),
    Key("FIT", "fit_plume_temp", "bool", None, geometries=_GEO_LAYER,
        none="inherit from *GEOMETRY",
        help="Per-window override: fit the plume temperature (plume_temp)"),
    Key("FIT", "fit_atm_temp", "bool", None, geometries=_GEO_LAYER,
        none="inherit from *GEOMETRY",
        help="Per-window override: fit the atmospheric temperature"),
    Key("FIT", "fit_r0", "flags", None, choices=tuple(POSSIBLE_AEROSOLS),
        item="aerosol", none="inherit from *RETRIEVAL",
        help="Per-window override: fit the effective radius (r0_SPECIES) of every "
             "aerosol in this window (True / False) or of those named"),
    Key("FIT", "fit_dual_atm", "flags", None, choices=tuple(POSSIBLE_GASES),
        item="gas", geometries=frozenset({LAYER, SOLAR}),
        none="inherit from *RETRIEVAL",
        help="Per-window override: fit the ambient part (GAS_atm) of every dual "
             "gas in this window (True / False) or of those named"),
    Key("FIT", "fit_wt", "flags", None, choices=tuple(POSSIBLE_AEROSOLS),
        item="aerosol", none="inherit from *RETRIEVAL",
        help="Per-window override: fit the composition (wt_SPECIES, H2SO4_aq only) "
             "of every aerosol in this window (True / False) or of those named"),
    Key("FIT", "model_plume_emission", "bool", None, geometries=_GEO_LAYER,
        none="inherit from *GEOMETRY",
        help="Per-window override: model plume gas emission"),
    Key("FIT", "tracer", "str", None, choices=PATH_TRACERS, geometries=_GEO_LAYER,
        none="not the path window",
        help="*PATH only, required there: the well-mixed ambient gas whose fitted "
             "column measures the source-instrument path (a diagnostic; it changes "
             "no fit). An atm_gas of this window, a plume gas or target in none"),
    Key("FIT", "plume_temp_from", "str", None, geometries=_GEO_LAYER,
        none="the window's own plume_temp",
        help="Label of an earlier window fitting plume_temp (e.g. FIT0); its "
             "per-spectrum value is held fixed here"),
    Key("FIT", "atm_temp_from", "str", None, geometries=_GEO_LAYER,
        none="the window's own atm_temp",
        help="Label of an earlier window fitting atm_temp (e.g. FIT0); its "
             "per-spectrum value is held fixed here"),
    Key("FIT", "shift_from", "str", None,
        none="the a priori shift",
        help="Label of an earlier window (e.g. FIT0); its per-spectrum fitted "
             "shift is this window's starting shift, still fitted here. For a "
             "window whose shift can lock onto a wrong solution"),
)

# =============================================================================
# Name patterns
# =============================================================================

#: Keys whose name carries a parameter or species, by section.
PATTERNS: Mapping[str, KeyPattern] = MappingProxyType({
    "sigma_prior": KeyPattern(
        prefix="sigma_prior_",
        key=Key("RETRIEVAL", "sigma_prior_<param>", "float", None, **_POSITIVE,
                expect="a positive number (the prior 1-sigma of parameter '{name}')",
                help="OE prior 1-sigma of any parameter by name (e.g. sigma_prior_fov); "
                     "wins over a *DEFAULTS sigma_prior"),
        name_kind="parameter"),
    "background": KeyPattern(
        prefix="background_",
        key=Key("PLOT", "background_<gas>", "float", None, unit="ppmv", low=0.0,
                expect="a VMR in ppmv (>= 0)",
                none="standards.BACKGROUND_VMR (CO2 420, CO 0.1, CH4 1.9 ppmv)",
                help="Ambient VMR shown on ratio panels (layer)"),
        names=tuple(POSSIBLE_GASES), name_kind="gas"),
})

GAS, AEROSOL = "gas", "aerosol"

#: ``*DEFAULTS`` fields, written ``<SPECIES>_<field>``, by species kind.  They
#: override ``standards.GAS_DEFAULTS`` / ``AERO_DEFAULTS``; ``default`` is the
#: fallback for a species those tables do not list.
DEFAULTS_FIELDS: Mapping[str, Mapping[str, Key]] = MappingProxyType({
    GAS: MappingProxyType({k.name: k for k in (
        Key("DEFAULTS", "conc", "float", 1.0, unit="ppmv", **_POSITIVE,
            help="Reference concentration: the column the scaling factor is relative to"),
        Key("DEFAULTS", "min", "float", 0.0,
            help="Lower bound of the scaling factor (not for a 2-D continuum table)"),
        Key("DEFAULTS", "max", "float", None, none="unbounded",
            help="Upper bound of the scaling factor (not for a 2-D continuum table)"),
        Key("DEFAULTS", "sigma_prior", "float", None, **_POSITIVE,
            none="derived from the bounds", help="OE prior 1-sigma of the scaling factor"),
    )}),
    AEROSOL: MappingProxyType({k.name: k for k in (
        Key("DEFAULTS", "conc", "float", 1e-3, unit="g m⁻³", **_POSITIVE,
            help="Reference concentration: the mass column the scaling factor is relative to"),
        Key("DEFAULTS", "size", "float", 1.0, unit="µm", **_POSITIVE,
            help="A priori median radius r0 (clipped to the size bounds)"),
        Key("DEFAULTS", "min_size", "float", None, unit="µm", **_POSITIVE,
            none="lowest LUT radius", help="Lower bound of r0"),
        Key("DEFAULTS", "max_size", "float", None, unit="µm", **_POSITIVE,
            none="highest LUT radius", help="Upper bound of r0"),
        Key("DEFAULTS", "comp", "float", 0.75, low=0.0, high=1.0,
            help="A priori weight fraction (H2SO4; clipped to the LUT range)"),
        Key("DEFAULTS", "sigma_prior", "float", None, **_POSITIVE,
            none="derived from the bounds", help="OE prior 1-sigma of the mass scaling factor"),
    )}),
})

#: Every ``*DEFAULTS`` field name, longest first.  Order matters: field names
#: contain underscores, so 'max_size' must be tried before 'size'.
_FIELDS_BY_LENGTH: tuple[str, ...] = tuple(sorted(
    set(DEFAULTS_FIELDS[GAS]) | set(DEFAULTS_FIELDS[AEROSOL]), key=len, reverse=True))

#: Section descriptions, for the generated reference.
SECTION_HELP: Mapping[str, str] = MappingProxyType({
    "DATA":      "Point to the data directory and specify file filtering",
    "MODEL":     "Forward model engine settings (RFM and mieEODG)",
    "GEOMETRY":  "Measurement geometry and geometry-specific forward model flags",
    "PREPROCESS": "What is done to the spectra before the fits (optional section)",
    "RETRIEVAL": "Retrieval method and parameters passed to the forward model",
    "DEFAULTS":  "Per-species prior overrides, over the built-in tables in standards.py",
    "PLOT":      "Gas ratios and live plotting (optional section)",
    "FIT":       "Fit window configuration (one *FIT0, *FIT1, ... section per window; "
                 "*PATH for the path window)",
})

# =============================================================================
# Lookup
# =============================================================================

def lookup(section: str, name: str) -> Key | None:
    """
    The :class:`Key` for ``name`` in ``section``, or the pattern's value spec.

    Parameters
    ----------
    section : str
        Section name (``'FIT'`` for any ``*FITn``).
    name : str
        Key name, any case.

    Returns
    -------
    Key or None
        ``None`` for a key the catalogue does not know.  ``*DEFAULTS`` keys
        are resolved with :func:`defaults_field`, not here.
    """
    key = KEYS.get((section, name.lower()))
    if key is not None:
        return key
    pattern = match_pattern(section, name)
    return pattern[0].key if pattern is not None else None

def match_pattern(section: str, name: str) -> tuple[KeyPattern, str] | None:
    """``(pattern, <name> part)`` for a pattern key of ``section``, else ``None``."""
    for pattern in PATTERNS.values():
        if pattern.key.section != section:
            continue
        part = pattern.match(name)
        if part is not None:
            return pattern, part
    return None

def section_keys(section: str) -> tuple[Key, ...]:
    """Every catalogued key of ``section``, in file order."""
    return tuple(k for (sec, _), k in KEYS.items() if sec == section)

def path_keys() -> tuple[Key, ...]:
    """Every path-valued key."""
    return tuple(k for k in KEYS.values() if k.is_path)

def default(section: str, name: str, geometry: str | None = None) -> object:
    """
    The default of ``section.name`` (in ``geometry`` where it differs).

    The config dataclasses take their field defaults from here.
    """
    return KEYS[(section, name)].default_for(geometry)

_SPECIES_BY_LOWER: Mapping[str, str] = MappingProxyType(
    {s.lower(): s for s in (*POSSIBLE_GASES, *POSSIBLE_AEROSOLS)})

def species_kind(species: str) -> str | None:
    """``'gas'``, ``'aerosol'`` or ``None`` for an unknown species."""
    if species in POSSIBLE_AEROSOLS:
        return AEROSOL
    if species in POSSIBLE_GASES:
        return GAS
    return None

def split_species_field(key: str) -> tuple[str, str] | None:
    """
    Split a ``*DEFAULTS`` key into ``(SPECIES, field)``.

    The boundary is found by matching ``field`` against the known field names,
    longest match first, rather than by splitting positionally on the last
    underscore.  A positional split reads ``ASH_max_size`` as species
    ``ASH_MAX`` field ``size``, which silently made ``min_size`` and
    ``max_size`` unreachable from config.

    The union of gas and aerosol fields is used for the split; whether the
    field is legal *for that species* is a separate check, so that a gas given
    ``max_size`` reports an unknown field rather than an unknown species.

    Parameters
    ----------
    key : str
        A ``*DEFAULTS`` key, e.g. ``'ash_max_size'``.

    Returns
    -------
    tuple[str, str] or None
        ``(SPECIES, field)``, the species in its registry spelling (matched
        case-blind, since the parser lower-cases keys: ``hcl_conc`` is HCl;
        upper-cased when unknown) and the field lower-cased, or *None* if the
        key ends in no recognised field name.
    """
    lowered = key.lower()
    for name in _FIELDS_BY_LENGTH:
        suffix = "_" + name
        if lowered.endswith(suffix) and len(key) > len(suffix):
            species = key[: -len(suffix)]
            return _SPECIES_BY_LOWER.get(species.lower(), species.upper()), name
    return None

def defaults_field(key: str) -> Key | None:
    """
    The value spec of a ``*DEFAULTS`` key.

    The species' own field where it has one; otherwise any field of that name
    (for the value type only: whether the field is legal for the species is
    the validator's check).
    """
    split = split_species_field(key)
    if split is None:
        return None
    species, name = split
    kind = species_kind(species)
    if kind is not None and name in DEFAULTS_FIELDS[kind]:
        return DEFAULTS_FIELDS[kind][name]
    return DEFAULTS_FIELDS[GAS].get(name) or DEFAULTS_FIELDS[AEROSOL][name]
