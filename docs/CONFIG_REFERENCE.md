# plumeIR config reference

Generated from `plumeIR/config/keys.py` by `python -m plumeIR.config.keydoc`;
do not edit by hand.

A config is a text file of sections, `*DATA`, `*MODEL`, `*GEOMETRY`, the
optional `*PREPROCESS`, `*RETRIEVAL`, `*DEFAULTS`, the optional `*PLOT`,
one `*FIT0`, `*FIT1`, ... per fit window, and the optional `*PATH` (layer),
each followed by `key : value` lines. `#` starts a comment
(inside a value only after a space, so a path may contain `#`). Key names are
case-blind.

Values are read by the key's type:

| Type | Written | Notes |
|---|---|---|
| bool | `True` / `False` | |
| int, float | `3`, `0.02`, `1e-3` | |
| str | text as written | never split, never read as a number (`filter_string : 2021` is text) |
| path | a file or directory | `~` and `$VAR` expanded; a relative path is taken from the config file's directory, then the working directory (RFM profiles also from `<rfm_dir>/atm`) |
| list | `H2O, CO2` | always a list, also of one item |
| window | `2020, 2150` | start and stop |

`None` means "not set" for every key: the default applies. A key the
geometry does not read is ignored with a warning, as is a key plumeIR does not
know.

## `*DATA`

Point to the data directory and specify file filtering.

| Key | Type | Default | Unit | Allowed | Description |
|---|---|---|---|---|---|
| `data_dir` | path | required |  |  | Directory containing the spectral data files |
| `filter_files` | bool | `False` |  |  | Filter files by name with filter_string |
| `filter_string` | str | `None` |  |  | Only keep files whose name contains this string. None = keep all |
| `filter_ext` | str | `None` |  |  | Only keep files with this extension (e.g. 0, spc). None = all extensions |
| `max_spec` | int | `None` |  | > 0 | Maximum number of spectra to process (the earliest by acquisition time). None = all |
| `utc_offset` | float | `None` | hours | in [-14, 14] | UTC offset of the times as written in the files: for MIDAC the offset of the acquisition computer's clock (e.g. 1 for a laptop on UK summer time), whatever the site's own time zone; Bruker OPUS writes UTC, so 0. Overrides the files. Required for solar unless elev is set. None = the zone the files state (UTC for Bruker OPUS); unknown for MIDAC, whose times are then reported as recorded |
| `clock_offset_s` | float | `0.0` | s |  | Correction for a computer clock that has drifted from true time, added after the time-zone conversion: time_utc = recorded - utc_offset + clock_offset_s |

## `*MODEL`

Forward model engine settings (RFM and mieEODG).

| Key | Type | Default | Unit | Allowed | Description |
|---|---|---|---|---|---|
| `nperwn` | float | `25.0` | points per cm⁻¹ | > 0 | Model spectral sampling |
| `model_padding` | float | `50.0` | cm⁻¹ | > 0 | Padding added to each side of the fit window for ILS convolution |
| `cache_dir` | path | `None` |  |  | Directory for caching pre-computed references. None = ~/.plumeIR/cache/ |
| `plume_temp_step` | float | `10.0` | K | in (0, 700] | Largest temperature spacing between the nodes of the plume gas tables (interpolation error goes as its square; a finer axis costs build time and disk, not fit time) |
| `atm_temp_step` | float | `5.0` | K | in (0, 100] | Largest temperature spacing between the nodes of the ambient gas tables (layer geometry) |

## `*GEOMETRY`

Measurement geometry and geometry-specific forward model flags.

| Key | Type | Default | Unit | Allowed | Geometries | Description |
|---|---|---|---|---|---|---|
| `type` | str | required |  | one of layer, emission, solar | all | Measurement geometry |
| `plume_thickness` | float | required in emission; layer: `0.05`; else `None` | km | > 0 | all | Thickness of the plume layer. None = no plume (solar) |
| `plume_temp` | float | required in layer; else `None` | K | > 0 | all | Plume temperature, plume_temp (a priori when fitted). None = ambient at plume_height, from the atmosphere profile (emission, solar) |
| `obs_temp` | float | `None` | K | > 0 | all | Air temperature measured at the observer, at the time of measurement. Layer: the ambient path's temperature (the parameter atm_temp is held at it, or fitted from it). Emission and solar: the profile's temperature at obs_height, the offset tapering to none 2 km above it over a sounding, to the tropopause over the climatology alone. None = layer: required (or a temp column in obs_log); emission and solar: the profile's |
| `obs_pres` | float | `None` | hPa | > 0 | all | Air pressure measured at the observer, at the time of measurement. Layer: the ambient path's pressure, at which the gas tables are built, and plume_pres unless set. Emission and solar: the whole profile's pressures are scaled to it at obs_height; solar: also the Xgas dry-air column. None = layer: required (or a pres column in obs_log); emission and solar: the profile's |
| `obs_rh` | float | `None` | % | in (0, 100] | all | Relative humidity over water measured at the observer, at the time of measurement. Layer: the ambient H2O reference column (unless *DEFAULTS H2O_conc is set) and the H2O background on the ratio panels. Emission and solar: the profile's H2O at obs_height, the scaling tapering to none 2 km above it. None = layer: H2O_conc, no H2O background on the ratio panels; emission and solar: the profile's |
| `obs_log` | path (must exist) | `None` |  |  | all | CSV of readings at the observer that change over the series: a time column (in the spectra's clock, no time zone) and any of temp [K], pres [hPa], rh [%]. Interpolated to each spectrum (none may lie outside the log); what is built once per series uses the log's median. A quantity in the log may not also be given as a single value; not with dt_prox_from. None = the single obs_temp, obs_pres, obs_rh |
| `pathlength` | float | required in layer | km | > 0 | layer | Total geometric path length through plume and atmosphere |
| `plume_pres` | float | `None` | hPa | > 0 | layer | Plume gas pressure. None = obs_pres (or the obs_log median) |
| `path_tracer` | str | `None` |  | one of CH4, N2O | layer | Deprecated (use a *PATH section with tracer): well-mixed ambient gas whose fitted column checks pathlength in every window that fits it (a diagnostic; it changes no fit). None = no path diagnostic |
| `fit_plume_temp` | bool | `False` |  |  | layer and emission | Fit the plume temperature (plume_temp); emission needs an explicit plume_temp, since its bounds sit about the a priori |
| `fit_atm_temp` | bool | `False` |  |  | layer | Fit the path temperature (the parameter atm_temp), starting from obs_temp; held at obs_temp when False |
| `model_plume_emission` | bool | `False` |  |  | layer | Model thermal emission from the hot plume gas, at its own temperature plumeE_temp (TIR windows only) |
| `fit_source_temp` | bool | `False` |  |  | layer | Fit the background source temperature |
| `source_temp` | float | `1500.0` | K | > 0 | layer | A priori source temperature |
| `no_gas` | bool | `False` |  |  | layer | No-gas reference spectrum: not available in v3.0, must be False |
| `plume_height` | float | required in emission; else `None` | km | > 0 | emission and solar | Height of the plume centre above sea level. None = no plume (solar) |
| `elev` | float | required in emission; else `None` | degrees | in (0, 90] | emission and solar | Elevation angle of the line of sight above the horizon (emission); solar: a fixed true solar elevation for every spectrum, overriding the ephemeris (synthetic data, files without usable times). None = solar: the sun's true elevation from the ephemeris, per spectrum |
| `obs_height` | float | required in emission, solar; else `None` | km | > 0 | all | Observer altitude above sea level (layer: recorded in summary.txt). None = not recorded (layer) |
| `atm_path` | path (must exist) | required in emission, solar |  |  | emission and solar | RFM-format atmosphere profile (a bare name is also looked for in RFM's atm directory); with a sounding or observer measurements, the climatology they adjust |
| `sounding` | path (must exist) or `auto` | `None` |  |  | emission and solar | Merge a radiosonde sounding into atm_path: a sounding file (University of Wyoming CSV or text list), or auto (download the sounding nearest lat/lon and the series' median time). The observer measurements then adjust the merged profile. Heights are rebuilt hydrostatically; the profile built is written to the cache and recorded in summary.txt. None = atm_path as it is (moved to obs_temp, obs_pres, obs_rh where given) |
| `sounding_max_km` | float | `300.0` | km | > 0 | emission and solar | sounding auto: farthest station accepted |
| `sounding_max_hours` | float | `12.0` | h | > 0 | emission and solar | sounding auto: farthest launch time from the series' median time accepted |
| `lat` | float | `None` | degrees | in [-90, 90] | all | Site latitude, north positive (layer: recorded in summary.txt). None = solar: required unless elev is set; emission: required with a sounding or observer measurements; layer: not recorded |
| `lon` | float | `None` | degrees | in [-180, 180] | all | Site longitude, east positive (layer: recorded in summary.txt). None = solar: required unless elev is set; emission: required with sounding auto; layer: not recorded |
| `slant_path` | str | `ray_traced` |  | one of ray_traced, plane_parallel | solar | Slant path through the atmosphere: ray_traced (spherical shells with refraction, RFM's upward ray) or plane_parallel (the vertical path times 1/sin(elevation), for comparison; 0.2-1% off at 20-40 degrees, more below) |
| `solar_strength` | float | `1.0` |  | in [0, 3] | solar | Strength of the solar lines: an exponent on the solar spectrum (a scaling of its optical depth), for an atlas whose lines are deeper or shallower than this instrument sees them (e.g. a disk-centre atlas against a full-disk view). The solar spectrum itself is always on in solar fits |
| `fit_solar_strength` | bool | `True` |  |  | solar | Fit solar_strength per spectrum, starting from solar_strength (measured 0.80-0.82 in the SO2 and N2O windows, 0.97 in the HCl window) |
| `solar_shift` | float | `0.0` | cm-1 |  | solar | Wavenumber shift added to the solar spectrum before it is put on the model grid (exact, on the atlas's own sampling): the atlas's offset from the telluric scale, which the fitted shift cannot take since it moves both |
| `min_elev` | float | `10.0` | degrees | in (0, 90) | solar | Spectra with a lower true solar elevation are skipped (counted in the log): below ~10 degrees one profile no longer represents the path |
| `tracking` | str | `manual` |  | one of manual, active | solar | How the sun was followed: manual (the disk is often partly cut off; the elevation uncertainty is estimated per spectrum from its signal level) or active (a sun tracker; pointing_error) |
| `pointing_error` | float | `0.01` | degrees | >= 0 | solar | 1-sigma pointing error of an active sun tracker |
| `fit_dt_prox` | bool | `True` |  |  | emission | Fit the proximal layer temperature offset |
| `dt_prox` | float | `0.0` | K |  | emission | A priori proximal layer temperature offset (held at it when fit_dt_prox is False) |
| `dt_prox_from` | str | `None` |  | one of opaque_bt | emission | Hold dt_prox per spectrum from a measurement: opaque_bt, the spectrum's opaque-band brightness temperature (the air at the instrument) minus the profile's temperature at obs_height (with obs_temp, the remainder after the thermometer). Needs the CO2 band below 700 cm-1 or the H2O band at 1450-1550 cm-1 in the spectra; not with fit_dt_prox : True, not with obs_log. None = dt_prox as configured |
| `fit_dt_dist` | bool | `True` |  |  | emission | Fit the distal layer temperature offset (held at dt_dist when False) |
| `dt_dist` | float | `0.0` | K |  | emission | A priori distal layer temperature offset |
| `h2o_scaling` | int | `3` |  | one of 0, 1, 2, 3 | emission | Number of atmospheric layers the shared H2O_sc parameter scales (0 disables it) |
| `model_aero_scattering` | bool | `False` |  |  | emission | Add the aerosol single-scattering source term to the plume |
| `fit_difference` | bool | `False` |  |  | emission | Fit plume minus clear sky (not supported in v3.0) |
| `use_bbt` | bool | `False` |  |  | emission | Convert spectra to brightness temperature before fitting |
| `bb_drift` | bool | `True` |  |  | emission | Correct for blackbody reference drift over time |
| `clear_drift` | bool | `True` |  |  | emission | Correct for clear-sky reference drift over time |

## `*PREPROCESS`

What is done to the spectra before the fits (optional section).

| Key | Type | Default | Unit | Allowed | Geometries | Description |
|---|---|---|---|---|---|---|
| `subtract_self` | bool | layer: `False`; emission: `True` |  |  | layer and emission | Subtract the instrument self-emission spectrum before fitting |
| `self_file` | path (must exist) | `None` |  |  | layer | Self-emission spectrum. None = find '*self*' files in the data directory |
| `background` | str | `report` |  | one of off, report, apply | layer | Additive background from the opaque bands (self-emission scale and zero level): off, report (measured and written), or apply (subtracted instead of the self spectrum, unclipped) |
| `registration` | str | `report` |  | one of off, report, apply | layer and emission | Wavenumber shift and scale by cross-correlation with a model spectrum: off, report (measured and written), or apply (the wavenumber axis corrected before the fits, per spectrum; shift still fitted) |
| `min_sun_fraction` | float | `0.2` |  | in [0, 1] | solar | Spectra whose sun fraction (98th percentile of the single beam over 1750-3000 cm-1, or over >= 4000 cm-1 for a NIR window, against the full-sun level) is below this in any range the windows use are skipped, or only flagged with full_sun : trailing: a sun mostly outside the field of view, or cloud. 0 keeps every spectrum. Below 0.2 the fits break down (2021-08-12 data) |
| `full_sun` | str | `series` |  | one of series, trailing | solar | What the full-sun level (the 95th percentile of the spectra's levels) is taken over: series, or trailing, the full_sun_window minutes up to each spectrum, which needs no later spectra |
| `full_sun_window` | float | `60.0` | min | > 0 | solar | full_sun : trailing: length of the window |
| `full_sun_warmup` | int | `10` |  | >= 0 | solar | full_sun : trailing: a sun fraction resting on this many spectra or fewer is marked provisional |
| `reference_spectra` | int | `10` |  | >= 1 | layer | Number of first spectra whose median top hull is the reference for the relative scale and temperature (taken from the start of the series, so it also works in real time) |

## `*RETRIEVAL`

Retrieval method and parameters passed to the forward model.

| Key | Type | Default | Unit | Allowed | Geometries | Description |
|---|---|---|---|---|---|---|
| `retrieval_method` | str | `nlls` |  | one of nlls, oe | all | Retrieval backend: nlls (non-linear least squares) or oe (optimal estimation) |
| `use_bounds` | bool | `True` |  |  | all | Apply parameter bounds during optimisation |
| `update_params` | bool | `False` |  |  | all | Seed each fit with the previous spectrum's result (serial runs only) |
| `fit_r0` | flags | `True` |  | one of AEROSOL, ASH, DUST, H2SO4_aq, HNO3_aq, ICE, OC, SOOT, WATER | all | Fit the aerosol effective radius (r0_SPECIES): True, False, or the aerosols whose size is fitted (the others held) |
| `fit_wt` | flags | `False` |  | one of AEROSOL, ASH, DUST, H2SO4_aq, HNO3_aq, ICE, OC, SOOT, WATER | all | Fit the aerosol composition (wt_SPECIES, H2SO4_aq only): True, False, or the aerosols whose composition is fitted |
| `fit_dual_atm` | flags | solar: `False`; else `True` |  | one of 23 names (see `plumeIR.constants`) | layer and solar | Fit the ambient part (GAS_atm) of a gas listed both in atm_gases and plume_gases: True, False (held at the a priori), or the gases whose ambient part is fitted |
| `stage_fov` | bool | solar: `True`; else `False` |  |  | all | Fit in two stages when fov is fitted: first with fov held at its starting value, then everything from that solution with fov free (guards against fov running away from a poor start; on by default for solar, where the SO2 window needs it, off elsewhere, where it costs 3-10x for no gain) |
| `fit_fov` | bool | `True` |  |  | all | Fit the instrument field of view |
| `fov` | float | layer: `0.04`; solar: `0.04`; else `0.02` | rad | in (0, 1) | all | Field of view: the starting value when fit_fov is True, the value used when it is False |
| `fit_broad_frac` | bool | `False` |  |  | all | Fit the fraction of the line shape in a second, broader Gaussian component (an instrument whose line shape a uniform FOV cannot describe, e.g. scattering optics) |
| `broad_frac` | float | `0.0` |  | in [0, 1] | all | Fraction of the line shape in the broad component (0: off; the a priori when fitted) |
| `fit_broad_width` | bool | `False` |  |  | all | Fit the width of the broad line-shape component |
| `broad_width` | float | `0.5` | cm⁻¹ | > 0 | all | Standard deviation of the broad line-shape component's Gaussian |
| `fit_max_opd` | bool | `False` |  |  | all | Fit the maximum optical path difference |
| `max_opd` | float | `1.8` | cm | > 0 | all | Maximum optical path difference. None = read from the data files; 1.8 where they do not record it |
| `apod_type` | str | `NB medium` |  | one of Boxcar, Uniform, Triangular, Blackman-Harris, Happ-Genzel, Hamming, Lorenz, Gaussian, NB weak, NB medium, NB strong, Cosine | all | ILS apodization function. None = read from the data files; NB medium where they do not record it |
| `fit_shift` | bool | `True` |  |  | all | Fit the wavenumber shift |
| `shift` | float | `0.0` | cm⁻¹ |  | all | A priori wavenumber shift |
| `fit_offset` | bool | `False` |  |  | all | Fit an additive spectral offset |
| `offset` | float | `0.0` |  |  | all | A priori spectral offset |

Keys named by pattern:

| Key | Type | Default | Unit | Allowed | Description |
|---|---|---|---|---|---|
| `sigma_prior_<param>` | float | `None` |  | > 0 | OE prior 1-sigma of any parameter by name (e.g. sigma_prior_fov); wins over a *DEFAULTS sigma_prior |

## `*PLOT`

Gas ratios and live plotting (optional section).

| Key | Type | Default | Unit | Allowed | Description |
|---|---|---|---|---|---|
| `ratios` | list | `None` |  |  | Species ratios y:x, e.g. HCl:SO2, CO2:SO2 (targets of active windows). None = no ratios |
| `scroll` | int | `200` |  | >= 3 | Number of latest spectra highlighted and regressed while a run is live |
| `regression` | str | `odr` |  | one of odr, siegel, theil | Ratio regression: odr (orthogonal distance regression, weighted by both columns' fit errors, solved by York et al. 2004), siegel (Siegel repeated medians) or theil (Theil-Sen) |
| `color_by` | str | `None` |  |  | Colour of the points on the ratio plots: a target (e.g. N2O, plume_temp), any window's parameter or fit quality (FIT3_atm_temp, FIT1_R2), time, sun_fraction (solar), tracer (layer: the path from *PATH; solar: XN2O), plume (the SO2 column, else the first target's) or species (the y species' own colour). None = one colour for every spectrum |

Keys named by pattern:

| Key | Type | Default | Unit | Allowed | Description |
|---|---|---|---|---|---|
| `background_<gas>` | float | `None` | ppmv | >= 0 | Ambient VMR shown on ratio panels (layer). None = standards.BACKGROUND_VMR (CO2 420, CO 0.1, CH4 1.9 ppmv) |

## `*FITn`

Fit window configuration (one *FIT0, *FIT1, ... section per window; *PATH for the path window).

Only active windows (`fit : True`) are checked beyond `fit`; "required" means required of an active window.

`*PATH` (layer, at most one) is a fit window whose only purpose is the path check: it takes the keys below, requires `tracer`, has no `targets`, and is labelled `PATH` in the results. The live display and the inspector show no fit panel for it.

| Key | Type | Default | Unit | Allowed | Geometries | Description |
|---|---|---|---|---|---|---|
| `fit` | bool | `False` |  |  | all | Include this window in the analysis |
| `fit_window` | window | required | cm⁻¹ |  | all | Spectral fit window: wn_start, wn_stop |
| `atm_gases` | list | `None` |  | one of 23 names (see `plumeIR.constants`) | all | Atmospheric gases. A gas also in plume_gases is fitted twice (layer only): ambient part GAS_atm over pathlength at atm_temp, plume part GAS. None = none |
| `plume_gases` | list | `None` |  | one of 23 names (see `plumeIR.constants`) | all | Plume gases. A gas also in atm_gases keeps its name for the plume part (targets, ratios) and gets GAS_atm for the ambient part (layer only). None = none |
| `plume_aero` | list | `None` |  | one of AEROSOL, ASH, DUST, H2SO4_aq, HNO3_aq, ICE, OC, SOOT, WATER | all | Plume aerosols. None = no aerosols |
| `targets` | list | `None` |  |  | all | Species and parameters reported as primary outputs (a species in one window only). None = none |
| `polydeg` | int | `3` |  | >= 0 | all | Degree of the multiplicative background polynomial (polydeg + 1 coefficients; in v2 it was the coefficient count, so v2's 3 is v3's 2) |
| `continuum` | list | `None` |  | one of H2O | all | Gases whose continuum follows VMR on a 2-D (T, VMR) table (e.g. H2O). Every table includes RFM's continuum. For a gas in both roles, the ambient part only. None = continuum scaled linearly with the column |
| `fit_plume_temp` | bool | `None` |  |  | layer | Per-window override: fit the plume temperature (plume_temp). None = inherit from *GEOMETRY |
| `fit_atm_temp` | bool | `None` |  |  | layer | Per-window override: fit the atmospheric temperature. None = inherit from *GEOMETRY |
| `fit_r0` | flags | `None` |  | one of AEROSOL, ASH, DUST, H2SO4_aq, HNO3_aq, ICE, OC, SOOT, WATER | all | Per-window override: fit the effective radius (r0_SPECIES) of every aerosol in this window (True / False) or of those named. None = inherit from *RETRIEVAL |
| `fit_dual_atm` | flags | `None` |  | one of 23 names (see `plumeIR.constants`) | layer and solar | Per-window override: fit the ambient part (GAS_atm) of every dual gas in this window (True / False) or of those named. None = inherit from *RETRIEVAL |
| `fit_wt` | flags | `None` |  | one of AEROSOL, ASH, DUST, H2SO4_aq, HNO3_aq, ICE, OC, SOOT, WATER | all | Per-window override: fit the composition (wt_SPECIES, H2SO4_aq only) of every aerosol in this window (True / False) or of those named. None = inherit from *RETRIEVAL |
| `model_plume_emission` | bool | `None` |  |  | layer | Per-window override: model plume gas emission. None = inherit from *GEOMETRY |
| `tracer` | str | `None` |  | one of CH4, N2O | layer | *PATH only, required there: the well-mixed ambient gas whose fitted column measures the source-instrument path (a diagnostic; it changes no fit). An atm_gas of this window, a plume gas or target in none. None = not the path window |
| `plume_temp_from` | str | `None` |  |  | layer | Label of an earlier window fitting plume_temp (e.g. FIT0); its per-spectrum value is held fixed here. None = the window's own plume_temp |
| `atm_temp_from` | str | `None` |  |  | layer | Label of an earlier window fitting atm_temp (e.g. FIT0); its per-spectrum value is held fixed here. None = the window's own atm_temp |
| `shift_from` | str | `None` |  |  | all | Label of an earlier window (e.g. FIT0); its per-spectrum fitted shift is this window's starting shift, still fitted here. For a window whose shift can lock onto a wrong solution. None = the a priori shift |

## `*DEFAULTS`

Per-species prior overrides, over the built-in tables in standards.py.

Keys are `<SPECIES>_<field>`, e.g. `SO2_conc : 5.0`, `ASH_max_size : 5`. Priority, highest first: this section, then `standards.GAS_DEFAULTS` / `AERO_DEFAULTS`, then the default below.

### Gas fields

| Key | Type | Default | Unit | Allowed | Description |
|---|---|---|---|---|---|
| `conc` | float | `1.0` | ppmv | > 0 | Reference concentration: the column the scaling factor is relative to |
| `min` | float | `0.0` |  |  | Lower bound of the scaling factor (not for a 2-D continuum table) |
| `max` | float | `None` |  |  | Upper bound of the scaling factor (not for a 2-D continuum table). None = unbounded |
| `sigma_prior` | float | `None` |  | > 0 | OE prior 1-sigma of the scaling factor. None = derived from the bounds |

### Aerosol fields

| Key | Type | Default | Unit | Allowed | Description |
|---|---|---|---|---|---|
| `conc` | float | `0.001` | g m⁻³ | > 0 | Reference concentration: the mass column the scaling factor is relative to |
| `size` | float | `1.0` | µm | > 0 | A priori median radius r0 (clipped to the size bounds) |
| `min_size` | float | `None` | µm | > 0 | Lower bound of r0. None = lowest LUT radius |
| `max_size` | float | `None` | µm | > 0 | Upper bound of r0. None = highest LUT radius |
| `comp` | float | `0.75` |  | in [0, 1] | A priori weight fraction (H2SO4; clipped to the LUT range) |
| `sigma_prior` | float | `None` |  | > 0 | OE prior 1-sigma of the mass scaling factor. None = derived from the bounds |
