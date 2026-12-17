# Changelog

- [Moving from v2 to v3](#moving-from-v2-to-v3): what changes for a v2 user, and by how much
- [3.0.0rc9](#300rc9--2026-12-16), [3.0.0rc8](#300rc8--2026-12-12), [3.0.0rc7](#300rc7--2026-12-08), [3.0.0rc6](#300rc6--2026-11-23), [3.0.0rc5](#300rc5--2026-11-18), [3.0.0rc4](#300rc4--2026-11-15), [3.0.0rc3](#300rc3--2026-11-13): the previews

---

# Moving from v2 to v3

plumeIR v3 is a rewrite of v2, not an update of it: no file is carried over.
v2 remains available at its tag (`v2.0`) in `jfsmekens/plumeIR`.

## What to do

1. **Start from an example** (`examples/*.ini`) rather than from a v2 config.
   A v2 config can be read: keys v3 does not know are named in warnings and
   ignored.
2. **Write v2's `polydeg : 3` as `polydeg : 2`**: it is now the degree.
3. **Leave `max_opd` and `apod_type` out**: they are read from the files.
4. **Expect different columns.** On the layer validation data SO2 agrees
   within 1%, but HCl, CO and CO2 are 1.5-1.9 times v2's.
5. **Install RFM yourself**; it is no longer in the repository (README).

## Changes that move retrieved columns

### Instrument line shape

- *ILS at the window centre.* v2 passed half the fit window's **width** where
  the window's **centre** wavenumber belonged. That shrank the field-of-view
  (FOV) broadening about 40-fold, which in effect switched it off. This is the
  origin of the v2/v3 column ratios, which order by line sharpness: HCl ×1.75,
  CO2 ×1.15, CO ×1.09, SO2 ×0.99 from this fault alone.
- *FOV self-apodisation is analytic* (a sinc in the OPD domain), so the
  kernel is smooth in `fov`. v2's integer-width boxcar never changed during a
  fit, leaving `fov` as a second, redundant wavenumber shift. HCl ratio
  scatter fell from 0.276 to 0.091.
- *The kernel is centred on its grid.* v2's kernel sat half a sample off
  centre (a full sample for odd grid lengths). A free wavenumber shift absorbed it,
  so no column changed, but the shift itself moves by +0.04 cm⁻¹ at the
  default grid.
- *The kernel holds the whole FOV box*, and the OPD grid no longer depends on
  `max_opd`. Previously a fitted FOV near its upper bound lost ~50% of an HCl
  column; now ≤ 1%.
- *Exact pedestal; the truncated tail goes to the tails.* v2 estimated the
  pedestal and renormalised the truncated kernel, which deepened every line.
  Layer columns were 2.4-4.7% low from this truncation alone; they are now
  converged to ≤ 0.15%.
- *`max_opd` and `apod_type` come from the data files.* The maximum OPD is
  half of `1/RES` for a double-sided interferogram (1.037 cm for the
  validation Bruker) and nearly the whole record for a single-sided one
  (2.058 cm for the validation MIDAC; see 3.0.0rc6). v2 configs
  pinned it at 2.0 cm (Bruker) or 1.8 cm (MIDAC), and a fitted FOV absorbed
  the error (85.6 mrad against a 30 mrad nominal on the Bruker).

Net effect on the layer validation dataset (418 spectra, `atm_temp` held at
the measured 284 K), v3/v2: SO2 1.007, HCl 1.902, CO 1.691, CO2 1.465
(as of rc6). The remaining HCl, CO and CO2 factors have not been
explained.

### Emission geometry

- *Two atmospheric layers instead of three.* v2's structure put a slice
  beside the plume and summed their emissions without either attenuating the
  other. That is wrong by a flat 14.1% of the plume signal, measured against a
  direct RFM run with a plume inserted. Below-plume and above-plume layers with
  the plume between them give exact sequential radiative transfer: 0.07-0.97%
  error, 15-189× better.
- *One RFM run per water-vapour scaling, read at the layer boundaries*
  (`*LEV`), instead of separate runs per layer. The layers now add up exactly
  to the full column, and the clear-sky radiance is consistent with them by
  construction. The per-slice build had a ~1.5% bias.
- *Layer optical depth is interpolated quadratically in the H2O scaling.*
  Radiance error falls from 3.6% to 0.15%, continuum baseline error from
  0.9% to 0.002%. This matters because aerosol sits on that baseline.
- *Layer temperature offsets are applied through an effective emission
  temperature per wavenumber*, keeping RFM's vertical structure. v2 discarded
  its RFM layer radiance in favour of a single-temperature graybody.
- *Aerosols carry extinction and absorption separately*: extinction attenuates,
  absorption sets the emission.
- *A distal O3 scaling.* On the validation data it retrieves 0.684: the
  standard profile's ozone is ~32% too high there.

### Plume temperature

- `dt_plume` (an offset moving only the emission level) is removed. A single
  `plume_temp` sets both the absorption line strengths and the Planck term, as
  Kirchhoff's law requires. The offset was degenerate with the column: it
  pinned at its bound in 3 of 5 spectra, and SO2 swung 140× against a measured
  2.9× change.
- `plume_temp : None` (the emission default) is the ambient temperature at
  `plume_height` from the profile, e.g. 289.7 K at 1 km for `mls.atm`. The
  former fixed 350 K was ~60 K too hot. The plume pressure is likewise read
  from the profile (902 mbar at 1 km), not fixed at 1013 mbar.
- Plume gas tables have a temperature axis per geometry: 300-1000 K for layer,
  220-400 K for emission and solar. Queries outside the axis raise; they no
  longer clamp. The old clamp gave absorption at 300 K for a 289.7 K plume.
- Layer: gas self-emission (`model_plume_emission`) belongs in thermal-infrared
  windows only. Elsewhere it makes the column unconstrained (CO-SO2
  correlation 0.79 → 0.24). A continuum gas (plume H2O) now contributes to the
  self-emission; it was silently dropped before.

### Lookup tables

- *2-D (temperature × VMR) H2O tables interpolate the cross-section OD/VMR
  linearly in VMR*, on log-spaced nodes, not the OD log-linearly. Line error
  falls from 1.7% to 0.05%, continuum error from 5% to ~0.
- *Solar H2O self-continuum scales quadratically with the column.* Plain
  linear scaling was wrong by tens of percent away from the a priori; the
  error is now ~1e-5.
- *Ambient gases are computed at the ambient pressure, over a 250-350 K axis,
  and queried at `atm_temp`.* Interpolation is linear between RFM nodes, where
  v2 used a degree-10 polynomial in temperature. Every gas table includes RFM's
  continuum.
- *Aerosol tables are computed on a 1 cm⁻¹ grid anchored to absolute
  wavenumbers*: ≤ 0.04% from a 0.2 cm⁻¹ reference, and 25-30× smaller.
- *The model grid is 25 points per cm⁻¹ (0.04 cm⁻¹).* Measured against 40, it
  is within 0.1% (layer) and 2% (emission).

### Emission calibration (blackbody two-point, `preprocess/emission.py`)

- Same quantities as v2 (`irf`, `L_inst`; agreement 1e-15), computed with one
  guarded division instead of two.
- Hot and cold targets are identified by their temperature in the file, not
  by filename.
- Points with no calibration information become NaN; v2 invented a response.
  Radiance is not clipped at zero.
- With several blackbody samples and drift fitting off, the samples are
  averaged. v2 took the last one.

### Gas ratios

- Orthogonal-distance regression is solved by York et al. (2004), weighted by
  both columns' fit errors. Its quoted error is scaled by √MSWD when the
  scatter exceeds those errors, and the MSWD is reported. On the layer
  validation data the slopes equal `scipy.odr`'s within 1.6e-6.

## Config changes

- **`polydeg` is now the polynomial's degree.** v2 built `polydeg`
  coefficients, so v2's `polydeg : 3` was a quadratic; v3 builds `polydeg + 1`,
  so the same line is a cubic. Use `polydeg : 2` in v3 to match a v2 config's
  `3`. v3 also evaluates the polynomial on a normalised [−1, 1] axis over the
  window, where v2 used absolute wavenumber. Measured on the layer validation
  data (August 2026, `fov` fixed): cubic against quadratic, SO2 ×1.000, HCl
  ×0.995, CO ×1.015 (per-spectrum r 0.89), CO2 ×0.977; R² changes by under
  5e-4.
- **Every key is in one catalogue**, `plumeIR/config/keys.py`, with its type,
  unit, default, limits and geometries. The reference
  (`docs/CONFIG_REFERENCE.md`) is generated from it. Values are read by type,
  and the whole config is checked before a run starts. An unknown key is a
  warning, not an error, so a v2 config can be read and its leftover keys
  are named.
- **New sections:** `*MODEL` (grids, reference cache), `*PREPROCESS` (what is
  done to the spectra before the fits; `subtract_self` is now here), `*PLOT`
  (gas ratios) and `*PATH` (layer: a check of the path length).
- **Renamed:** every fit flag is `fit_<parameter>`, and plume quantities are
  `plume_...` in every geometry (`gas_temp` is `plume_temp`); the full list is
  under [3.0.0rc6](#300rc6--2026-11-23).
- **Aerosol size parameters are radii** (`r0_<species>`, µm, mieEODG's
  convention), where v2 used diameters (`deff_`).
- **Removed:** `dt_plume` (see "Plume temperature"); `layer_model`,
  `e_file`, `use_source_e`, `force_param`, `seed_param`, `df_dir`,
  `use_residual`, `res_dir`, which nothing in v3 acts on.
- **Changed defaults:** `plume_temp` (emission) is ambient at `plume_height`
  instead of 350 K; `fit_difference` is False.
- **Refused at config time:** `fit_difference : True` (radiance difference
  fitting) and `no_gas : True` (a
  no-plume reference, planned for after v3.0).
- Paths: `~` and `$VAR` are expanded, and relative paths are resolved from the
  config file's folder. An RFM profile can be named on its own
  (`atm_path : mls.atm`).

## New since v2

- A command line, writing one results folder per run, with fitting in
  parallel. Ctrl-C keeps what is already fitted.
- A live display, saved figures, an inspector for finished series
  (`--plot`, `--save-plots`, `--inspect`), and plots of any retrieved quantity
  (`plumeIR plot`).
- A composition analysis: gas ratios, molar and mass fractions, and their
  evolution (`plumeIR analyse`).
- Solar occultation (plume columns and ratios in mid-infrared windows;
  the rest experimental).
- Plume aerosols through mieEODG: any species in its refractive-index database.
- References cached by content in `~/.plumeIR/cache/`.
- Each run records the plumeIR, rfmwrapper and mieEODG versions and commits.
- Experimental: optimal estimation; a gas fitted in both the ambient air and
  the plume.

## Removed since v2

- Radiance difference fitting, and v2's `bbtdiff`, which subtracted a radiance
  from a brightness temperature.
- SiF4: no adequate high-resolution cross-section exists.
- Excel output (CSV only).
- RFM inside the repository. RFM is obtained from its author (README, "Setting
  up RFM").
- Dependencies: PyMieScatt (replaced by mieEODG), scikit-learn, jcamp,
  pyspectra / spc-spectra (MIDAC `.spc` files are read by plumeIR itself), and
  `scipy.odr` (removed in SciPy 1.19; replaced by the York regression).

---

# Previews

## 3.0.0rc9 — 2026-12-16

The air measured at the instrument is entered the same way in every
geometry, and is always used. **Results are unchanged**: the layer (418
spectra) and emission (300) validation runs are bit-identical and load the
same cached references. Emission and solar change only for a config that
sets `obs_temp`, `obs_pres` or `obs_rh`, which none of the examples or
validation configs does. An old config is read, with a
warning naming each new key.

### The measurements at the instrument (`*GEOMETRY`)

- **`obs_temp` [K], `obs_pres` [hPa], `obs_rh` [%] in every geometry**:
  measurements at the instrument at the time of measurement. Before, the
  layer geometry called the first two `atm_temp` and `atm_pres` and the
  emission and solar geometries used them only with `sounding : surface`.
- **Layer.** `obs_temp` and `obs_pres` are required (they were already).
  `atm_temp` / `atm_pres` in a config are read as `obs_temp` / `obs_pres`,
  with a warning; given both ways, `obs_*` wins and the warning shows both
  values. `atm_temp` stays the name of the fitted path temperature (results,
  `targets`, `fit_atm_temp`, `atm_temp_from`, `atm_temp_step`), held at or
  fitted from `obs_temp`. `plume_pres` defaults to `obs_pres`. `lat`,
  `lon`, `obs_height` are accepted and recorded in `summary.txt`.
- **Layer humidity.** `obs_rh` sets the ambient H2O reference column (the
  water the measured humidity holds at `obs_temp`, `obs_pres`) unless
  `*DEFAULTS H2O_conc` is given, which wins; the fitted H2O columns do not
  change, only what scaling 1 means. It also places the ambient point on H2O
  ratio panels, which `*PLOT rh` did: `*PLOT rh` is removed and read as
  `obs_rh`, with a warning.
- **Emission and solar: the measurements always move the profile**,
  whatever its source (the climatology alone, a sounding file, `auto`).
  `sounding : surface` is removed: it equals no sounding plus `obs_*`, and
  is read so, with a warning. Each offset is taken against the profile at
  `obs_height`; the pressure scales the whole column (heights rebuilt
  hydrostatically), the humidity tapers to no change 2 km above the
  observer, the temperature offset to zero 2 km above it over a sounding or
  at the tropopause over the climatology alone (as `surface` did). An entry
  more than 5 K or 5 hPa from the profile is applied with a warning. `lat`
  is required with any of them.
- **Solar `obs_pres`** now sets the profile's pressure as well as the Xgas
  dry-air column (it set only the latter unless `sounding : surface`).
- **Emission.** `summary.txt` compares the median opaque-band brightness
  temperature (`env_bt_opaque`, the air within metres of the instrument)
  with `obs_temp`, warning above 2 K. With `dt_prox_from : opaque_bt`,
  `dt_prox` is what remains after the thermometer.
- **`obs_log`: readings that change over a series.** A CSV with a `time`
  column (the spectra's clock, no time zone) and any of `temp`, `pres`, `rh`,
  interpolated linearly to each spectrum's mid-acquisition time; a spectrum
  outside the log is an error. A quantity comes from the log or from its
  single key, not both. What is built once per series (layer gas tables,
  the emission and solar profile) uses the log's median; per spectrum the
  layer `atm_temp` is held at (or fitted from) the logged temperature (so
  with a log it appears in every window's results, held), the
  emission `dt_prox` is the logged temperature minus the median and the
  `H2O_sc` start follows the logged humidity, and the solar Xgas dry-air
  column follows the logged pressure. `obs_log` and `dt_prox_from` cannot
  both be set. Entering readings live, from the GUI, is planned.
- **Outputs.** `results_wide.csv` gains `obs_temp`, `obs_pres`, `obs_rh`
  per spectrum (the values used; only those given). `summary.txt` gives
  their source (the values, or the log with its SHA-256, readings and span),
  each logged quantity's median and range over the spectra, and the site.
- Guide: section 3.0 is new; 3.1-3.3 and 7 updated.

### Python names

- `plumeIR.atmosphere.observer` is new: `read_observer_log`,
  `ObserverLog`, `resolve_observer`, `observe`, `ObserverReading`,
  `readings_table`. `Spectrum.observer` holds a spectrum's reading.
- `profile.adjust_to_surface` is now `adjust_to_observer(atm, obs_height,
  lat, *, temp, rh, pres, temp_taper)`; `ProfileRecord.mode` is `file`,
  `auto` or `climatology` (was `surface`), and its `observer` holds the
  entries.
- `PlotConfig.rh` and `SeriesResults(rh=)` are removed (the humidity is
  `geometry.obs_rh`); `analysis.data.ambient_column` reads it there too.
- `DryAirColumn.for_spectrum` and `.with_pressures` carry the logged
  pressures.

### Updated in this preview (2026-12-17)

- `examples/notebooks/01_command_line.ipynb` rerun top to bottom (one cell
  had been saved while still running). No result, key or Python name changed.

## 3.0.0rc8 — 2026-12-12

plumeIR is now a Python package first, a command line second (a GUI, not yet
written, will be third): everything a run, an inspection or an analysis does
is a library function, and the command line only calls them. **No retrieved
number changes, and the config keys and the files of a results folder are
unchanged,** except that the ratio regression now defaults to ODR and two
`ratios.csv` columns are renamed (below).
Figures change in look. Python names moved without aliases: a script written
against rc7 needs the new names listed at the end.

### Experimental in the layer geometry (added to this preview 2026-12-13)

- **HF and plume aerosols in the layer geometry are experimental**, with a
  warning at run time: no v3 validation. On the one dataset compared, HF
  reads 2.9 times v2's (HF/SO2 0.048 against 0.030), plausibly for the
  line-shape reason HCl does, which a comparison with v2 cannot confirm;
  WATER's fitted radius sits on its lower bound in most spectra. Aerosols
  remain supported in the emission geometry. The README's Validation section
  now says what the comparisons with earlier codes show and what they do not.
- **Two config keys removed**, both without effect: `*RETRIEVAL`
  `use_babs_aero` (the emission model always attenuates with aerosol
  extinction and emits with aerosol absorption) and the aerosol `*DEFAULTS`
  field `<AEROSOL>_sigma` (every aerosol table uses a log-normal width of
  1.5). A config that sets them is read, with a warning to delete them.

### Example data and notebooks (added to this preview 2026-12-13)

- **`plumeIR example-data NAME`** downloads the spectra of an example
  (`layer`, `emission`, `solar`, or `all`), checks their SHA-256 and unpacks
  them into `data/`, where `examples/*.ini` look when run from the
  repository's root; `plumeIR.example_data.fetch_example_data` from Python.
  The spectra are release assets of
  [jfsmekens/plumeIR-example-data](https://github.com/jfsmekens/plumeIR-example-data),
  CC BY 4.0.
- **Five notebooks in `examples/notebooks/`**, saved with their outputs: a
  run from the command line, the same run from Python step by step (reference
  build, one fit, the series), the composition analysis, the emission
  example and the solar example.
- **USAGE, "From Python"**: in a notebook, run `%matplotlib inline` once
  before using the plot functions; a figure that never went through pyplot is
  otherwise shown as text.

### Ratio regression

- **ODR is the default** (`*PLOT regression`), as in the analysis; it was
  Siegel, v2's default. A config that sets `regression` is unaffected (the
  layer example sets `odr`); one that does not now gets ODR lines in
  `summary.txt`, the canvas, the inspector and the ratio figures.
- **One name, ODR**, for orthogonal distance regression, in options, output
  and figures. York et al. (2004) is cited as the method that solves it; the
  word no longer names it. `--regression york` is gone (use `odr`), and
  figures and `summary.txt` say "ODR" where some said "York". In
  `analysis/ratios.csv` the ODR error is now `series_line_err` (see
  "Composition analysis" below).
- `r` in the inspector now cycles ODR, Siegel, Theil-Sen.

### Composition analysis

- **The ratio is the series line** (one ODR line through the series), with
  its ODR error, √MSWD-scaled. It was the pooled ratio, with block-jackknife
  errors.
- **Each ratio reports whether it changes along the series**:
  consecutive windows of `--width`, their slopes against their own scatter
  (χ²/dof, p) and ranked against time and against plume level (Spearman ρ, p),
  with a reading ("consistent with one ratio", "varies, without a trend",
  "changes with time / plume level"). New: `plumeIR.analysis.ratio_change`,
  `analysis/change.py`.
- **The pooled ratio and the jackknife errors are an option**: `plumeIR
  analyse --pooled`, `AnalysisSettings(pooled=True)`. Without it they are
  neither computed nor drawn (the overview, the moving-ratio and series
  figures). `series_ratios` computes no jackknife unless given
  `jackknife_width`.
- `ratios.csv`: `series_line_err` is the ODR error (it was the jackknife);
  new `windows`, `chi2_dof`, `p_windows`, `rho_time`, `p_time`,
  `rho_level`, `p_level`, `change`; `window_median` is gone (`window_p05`,
  `window_p95` stay, now the change test's windows: consecutive, no longer
  centred moving windows); with `--pooled`: `series_line_err_jk`, `pooled`,
  `pooled_err_jk`, `pooled_err_odr`, `pooled_mswd`, `pooled_windows`. Solar:
  `full_sun_change` beside `full_sun_line`; `full_sun_pooled` and
  `full_sun_pooled_err_jk` with `--pooled`.
- `analysis.txt`: a change table under the ratios; the pooled table with
  `--pooled`.
- `plumeIR plot ratio` no longer writes "quick look, not the quoted ratio"
  under its line, nor prints a stored pooled ratio
  (`stored_pooled_ratio` is gone).
- **The all-species fit takes one background per series**, as the series
  line (it took one per window), and the source count (`rank.csv`) uses the
  same. With `--pooled` the per-window form is reported beside it
  (`all_gas_pooled`, `all_gas_pooled_err_jk` in `ratios.csv`).
- **Its errors are formal**: from the fit's χ² in the ratios, each species'
  errors first scaled by the square root of its own reduced χ² where above
  1, and carried to the molar and mass fractions with their correlation.
  For two gases they equal the ODR errors. They were block-jackknife errors.
  New: `plumeIR.analysis.mlpca.ratio_covariance`,
  `plumeIR.analysis.components.species_scatter`.
- `composition` defaults to `intercept="group"` and `jackknife=False`; with
  `jackknife=True` the jackknife errors are extra columns (`ratio_err_jk`,
  `fraction_err_jk`, `mass_fraction_err_jk`, `n_blocks`). `rank_table`
  defaults to `intercept="group"`. `moving_composition` defaults to
  `jackknife_blocks=0`, formal errors per window, and keeps each window's
  covariance of the fractions (`MovingComposition.covariance`,
  `mass_covariance`) for the edges of the stacked fractions.
- **Aerosols are kept out of the multi-gas fit and the source count**: they
  condense in the plume from plume and ambient water, so they take in water
  from outside the gas mixture. The composition fits the gases together and
  each aerosol on its own line against the reference gas (its ODR line),
  from which its ratio and mass fraction follow; `Composition.fit` is the
  gas fit (`None` with one gas). `rank.csv` counts the gases only; with one
  gas there is no source count (`SeriesAnalysis.rank` is `None`). New
  `scatter` column of `ratios.csv` and of `composition`'s table: each gas's
  reduced χ² in the gas fit, each aerosol's line MSWD.
- Removed: `plumeIR analyse --no-jackknife` and `AnalysisSettings.jackknife`
  (no fit is slow enough to skip any more).

### Command line

- `plumeIR plot RESULTS_FOLDER fit [WINDOW ...] [--spectrum N|ID|TIME]`:
  one spectrum's fit in each window, or the windows named; the spectrum by
  its number (`-1` the last, the default), its id, or a time (the nearest).
- A test now runs the installed `plumeIR` command. An editable install made
  before rc8 keeps a launcher that imports `plumeIR.__main__.main`, which no
  longer exists; reinstall (`pip install -e . --no-deps`) to fix it.

### Python interface

- `import plumeIR` gives `plumeIR.run(config)` (a whole run, writing the
  results folder like the command line; `save=False` keeps it in memory),
  `plumeIR.start_run` (the fits as they come; `stop()` ends a run early),
  `plumeIR.load_results(folder)` (a finished folder reopened, no data, profile
  or RFM needed), `plumeIR.build_config`, `plumeIR.prepare_run` and
  `plumeIR.fit_spectrum(spectrum, setup)`. Each returns or holds a
  `SeriesResults`: columns, quantities, ratio regressions and the stored fits.
  `docs/USAGE.md`, "From Python".
- **Plot functions work on their own:** `plumeIR.plotting.plot_*` take
  library data and `ax=None`, make a figure without pyplot when given no
  axes, return `(fig, ax)`, and never show or save anything: `plot_fit`,
  `plot_ratio`, `plot_series`, `plot_scatter`, `plot_spectrum`, the analysis,
  composition, Xgas and preprocessing plots. The sets of figures the command
  line writes (`run_figures`, `analysis_figures`, `ratio_figures`,
  `preprocess_figures`, `xgas_figures`) return `{file name: figure}`;
  `save_figures` writes one.
- A script using `parallel=True` without an `if __name__ == "__main__":`
  guard now fails within seconds with an error naming the guard; it hung.

### Figures

- **One look for every scatter**: the run's ratio figure, `plumeIR plot
  ratio`, the analysis window scatter, the overview and the preprocessing
  correlations. Points 3.5 pt, spectra left out 3 pt and faint, fitted lines
  black dashed. `plumeIR plot ratio` draws error bars by default
  (`--no-errors`).
- The final `canvas.png` rings, in its ratios, the last spectrum, the one
  whose fits it shows.
- **One look for every time series** (`timeseries.png`, `plumeIR plot
  series`, the preprocessing series, the overview's reference column): one
  panel per quantity in its own units, points with 1σ bars joined by a thin
  line (`plumeIR plot series --no-join` for points alone). The line breaks at
  pauses in the acquisition and wherever a spectrum acquired between two
  drawn ones is not drawn (skipped, failed or not selected).
- **Pauses** are found by one rule everywhere: a step between acquired
  spectra longer than 5 times the median of the 50 steps before it (`gap`
  still overrides). A hole made only of spectra skipped before fitting (a
  solar series' cloud, for example) is no longer a pause, so the analysis no
  longer splits a series there.
- **Moving ratios** show their window: a grey scale bar of its width on
  every panel, and the ends where a centred window is cut short hatched.

### Removed

- `python -m plumeIR.analysis`: use `plumeIR analyse`.

### Renamed and moved Python names

Modules:

| rc7 | rc8 |
|---|---|
| `plumeIR.pipeline` | `plumeIR.series.prepare` (`prepare_run`, `prepare_spectra`, `stream_run`, `collect_run`, `RunSetup`) |
| `plumeIR.output` | `plumeIR.series.folder` (writers, `make_results_dir`, `StoredResults`, `RunInfo`), `plumeIR.series.summary` (`run_summary`, `preprocess_summary`), `plumeIR.series.fits` (`write_fits`, `read_fits`, `FitArchive`, `StoredFit`) |
| `plumeIR.output.load_results` | `plumeIR.load_results`, which returns a `SeriesResults` |
| `plumeIR.__main__` | `plumeIR.cli.main` |
| `plumeIR.analysis.cli` | `plumeIR.cli.analyse` |
| `plumeIR.plot_cli` | `plumeIR.cli.plot` |
| `plumeIR.sun_cli` | `plumeIR.cli.sun`; its check is `plumeIR.series.sun_check.check_solar_config` |
| `plumeIR.atmosphere.cli` | `plumeIR.cli.sounding` |
| `plumeIR._style` | `plumeIR.plotting.style` |
| `plumeIR.plotting.canvas`, `.inspector`, `.analysis_view` | `plumeIR.layouts.canvas`, `.inspector`, `.overview` |
| `plumeIR.plotting.panels` | removed: `plumeIR.plotting.fit` (`plot_fit`, `FitPlot`), `.ratio` (`plot_ratio`, `RatioPlot`), `.series` (`plot_series`); `TimeSeriesPanel` and `RatioPanel` in `plumeIR.layouts.canvas` |
| `plumeIR.plotting.analysis_figures` | `plumeIR.plotting.moving_ratios` (`ratio_figures`) |
| `plumeIR.plotting.ratio_fit` | `plumeIR.regression` (`fit_ratio`, `RatioFit`, `fit_correlation`) |

Classes and functions:

| rc7 | rc8 |
|---|---|
| `pipeline.run_from_config(config)` | `plumeIR.run(config, save=False)`, returning a `SeriesResults` (its `table` is what rc7 returned) |
| `plotting.state.SeriesState` | `plumeIR.SeriesResults` (the numbers) and `plumeIR.layouts.view_state.ViewState` (what a display shows, frozen) |
| `plotting.analysis_state.AnalysisState` | `plumeIR.analysis.windows.AnalysisWindows` (the numbers) and `plumeIR.layouts.overview_state.OverviewState` (the window shown) |
| `canvas.save_final_figures`, `save_analysis_figures`, `save_composition_figures`, `save_preprocess_figures`, `save_xgas_figures` | `plumeIR.plotting.run_figures`, `analysis_figures`, `ratio_figures`, `preprocess_figures`, `xgas_figures`, written by `save_figures` |
| `quantity_plots.scatter_figure`, `series_figure` | `plumeIR.plotting.plot_scatter`, `plot_series` |
| `draw_moving_ratio`, `draw_window_quality`, `draw_series_ratios`, `draw_window_scatter` | `plot_moving_ratio`, `plot_window_quality`, `plot_series_ratios`, `plot_window_scatter` |
| `draw_moving_composition`, `draw_rank_table`, `draw_residuals`, `draw_ratio_estimates`, `draw_composition_donut`, `draw_stacked_fractions` | `plot_moving_composition`, `plot_rank`, `plot_residuals`, `plot_ratio_estimates`, `plot_composition_donut`, `plot_stacked_fractions` |
| `draw_plume_reference`, `draw_xgas`, `draw_delta` | `plot_plume_reference`, `plot_xgas`, `plot_delta_x` |
| preprocessing `draw_spectrum`, `draw_registration`, `draw_background`, `draw_relative`, `draw_series`, `draw_scatter` | `plot_preprocess_spectrum`, `plot_registration`, `plot_background`, `plot_relative`, `plot_preprocess_series`, `plot_preprocess_scatter` |
| `analysis.data.time_segments` | `plumeIR.segments` (`acquisition_segments`, `acquisition_pauses`) |
| `constants.gas_cmap` | `plumeIR.plotting.gas_cmap` |

Every `plot_*` takes `ax=None` and returns `(fig, ax)`, where the `draw_*` it
replaces took a required `ax` first.

## 3.0.0rc7 — 2026-12-08

Needs **rfmwrapper 0.7.0** or later.

### Changes that move results

- Solar fits now always include the sun's own absorption lines, from the
  ACE-FTS solar atlas (Hase et al. 2010), which you download once (README).
  On the 2021-08-12 data the SO2-window residual falls from 1.12 to 0.45% and
  SO2 changes by ×0.88-0.91. `solar_strength` scales the lines and is fitted
  by default; it fits ~0.8 in the SO2 and N2O windows, which is not yet
  understood.
- **A held `dt_prox` or `dt_dist` now takes its configured value.** With
  `fit_dt_prox : False` (or `fit_dt_dist : False`) the offset was left out
  of the fit and treated as 0, whatever `dt_prox` (`dt_dist`) said.
- `fov` starts at 0.04 for layer and solar (was 0.02, and 0.021 in the layer
  example): a start well below the fitted 0.045-0.065 can trap the fit. On the layer
  validation data 18 of 418 SO2-window fits reach a better solution and no
  median column changes. `*RETRIEVAL stage_fov` fits `fov` in two stages (on
  by default for solar only).
- **Composition of solar series:** N2O fitted as an ambient gas is left out, since
  it measures the light path and not the plume. `--gases` includes it. Where it
  was a target, the fractions and the all-species ratios change; the ratios of
  the other gases to SO2 do not.

### Solar occultation

Supported for plume columns and ratios in mid-infrared windows. Start from
`examples/solar.ini` and the walkthrough in `docs/USAGE.md`.

- The sun's elevation comes from each spectrum's time and the site
  (`*DATA utc_offset`, `clock_offset_s`; `*GEOMETRY lat`, `lon`), and each
  ambient gas's slant optical depth from a ray traced through a round,
  refracting atmosphere (`slant_path`). The plume is a slant column.
- `plumeIR sun CONFIG` checks times, sun position and sun fraction before
  fitting.
- The *sun fraction* says how much of the sun each spectrum saw. Spectra below
  `*PREPROCESS min_sun_fraction` (0.2)
  are skipped; those below 0.9 are marked `sun_partial`, since columns read low there,
  and each ratio is also given from full-sun spectra alone. `full_sun :
  trailing` measures it without using later spectra.
- `results_long.csv` gains `vcd`, `vcd_error`, `vcd_sys`, `airmass` and
  `airmass_sys`.
- Experimental: Xgas of every ambient gas (`xgas_ppm`, `dry_air`) and its
  excess over a background, ΔX (`plumeIR analyse`, `xgas.csv`); a gas in both
  the ambient air and the plume (`fit_dual_atm`).

### Atmosphere profile

- `*GEOMETRY sounding` (emission and solar, off by default) adjusts the
  profile to the day, from a radiosonde file, the nearest sounding downloaded
  from the University of Wyoming (`auto`), or your own observations
  (`surface`). `plumeIR sounding` fetches one to look at. On the test data it moves
  solar SO2 by −0.5 to −0.7%, but emission SO2 by −13% or +16% depending on
  which sounding is used.
- `*GEOMETRY dt_prox_from : opaque_bt` (emission, off by default) takes the
  near-field air temperature from each spectrum's opaque bands. It brings SO2
  from four profiles to within 9% of each other (29% without it).

### Plots and analysis

- The points of the gas-ratio plots can be coloured by any quantity
  (`*PLOT color_by`, `--color-by`, `--ratio-color-by`).
- `plumeIR plot RESULTS_FOLDER`: any quantities against each other or time.
- The inspector takes `--ratios`, `--series`, `--regression` and a filter
  (`--where`, `--from`, `--to`), and the keys `c`, `f`, `r` and `i`. `f` and
  `r` no longer do full screen and home there: use Ctrl-F and `h`.
- `plumeIR analyse` writes a one-page `overview.png`; `--view` opens it in a
  window. Figures of the source count and of each window's scatter are in
  `diagnostics/`, and noisy windows no longer set the axes.
- `timeseries.png` shows one panel per target, in its own unit, with errors.
  Time series are not joined across acquisition gaps.

### Config

- `*FITn shift_from : FITm` starts a window's wavenumber shift at an earlier
  window's value.
- The air temperature and pressure at the instrument are `atm_temp` /
  `atm_pres` in layer and `obs_temp` / `obs_pres` in emission and solar.
  Using the other geometry's name is now an error; it used to be ignored with
  a warning.
- `results_wide.csv` gains `time_utc` where the time zone is known.

### Fixed

- `plumeIR analyse` failed on any series with a spectrum stamped on a whole
  second.
- `--analyse` failed on a series too short for a composition fit; it now logs
  a warning.

### Renamed: run, series, results folder

A *run* is now only the action of processing. The dataset one run processes
is a **series**, and what a run writes is a **results folder**. The rename is a clean break: the old names are not
kept as aliases. Results folders written by the previews still load and
analyse, and no number changes.

- **Command line.** The default parent folder is `./plumeIR_results`
  (was `./plumeIR_runs`; existing folders are not moved). The help and the
  metavar say `RESULTS_FOLDER` (was `RUN_FOLDER`).
- **Analysis output.** `ratios.csv` columns `series_line`,
  `series_line_err`, `series_line_err_york`, `series_line_mswd` (were
  `run_line*`); the `series` column or index level in `ratios.csv`,
  `rank.csv` and `moving_composition.csv` (was `run`); figures
  `analysis_series.png`, `composition_series.png`, `ratios_series.png` (were
  `*_runs.png`) and the per-series suffix `_seriesNN` (was `_runNN`);
  `analysis.txt` and figure legends say "series line" and "series".
- **Library, results folder:** `output.load_results` (`load_run`),
  `output.StoredResults` (`StoredRun`), `output.make_results_dir`
  (`make_run_dir`), `SeriesState.from_results_dir` and
  `Inspector.from_results_dir` (`from_run_dir`), `ResultsFolderError`
  (`RunFolderError`), `analysis.cli.run_analysis(results_dirs, ...)`
  (`run_dirs`).
- **Library, series:** `plotting.state.SeriesState` (`RunState`),
  `analysis.report.SeriesAnalysis` (`RunAnalysis`),
  `analysis.report.analyse_series` (`analyse_runs`),
  `analysis.ratios.series_ratios` (`run_ratios`),
  `plotting.analysis.draw_series_ratios` (`draw_run_ratios`);
  `CompositionTable.series` and `composition_table(series=)` (`run`),
  `by="series"` (`by="run"`).

## 3.0.0rc6 — 2026-11-23

### Maximum OPD of single-sided MIDAC files

- The MIDAC interferograms are single-sided (`IGRAMSIDE Single` in the SPC
  log), so the maximum OPD is nearly the whole record, not half of it:
  (POINTS − (ZPD − SKIP POINTS)) / LWN = **2.058 cm**, where 1.037 cm was
  read before. Bruker files record their acquisition mode (`AQM`): the
  double-sided ones keep the halving (1.037 cm here), and a single-sided one
  gives no value, so `max_opd` must be set in the config. On the layer
  validation data the fitted `fov` comes off its lower bound and agrees
  across windows (0.050-0.052), R² improves (CO window 0.98778 → 0.99201),
  and the columns fall: SO2 ×0.981, HCl ×0.929, CO ×0.801, CO2 ×0.829.

### Optional broad line-shape component

- New `*RETRIEVAL` keys `broad_frac`, `broad_width`, `fit_broad_frac`,
  `fit_broad_width`: a fraction of the line shape spread by a Gaussian, for
  instruments whose lines have a broader base than a field-of-view box gives.
  **Off by default; results without it are unchanged to the bit.** On a
  MIDAC with corroded mirrors it lowered the fitted `fov` to that of a
  second, sound MIDAC and raised the columns (HCl ×1.10, CO ×1.14, CO2
  ×1.07); on the sound instrument it changed nothing. Fit it once per
  instrument and hold it; do not fit it in the SO2 window.

### Config

- **Fit flags are `fit_<parameter>`, and plume quantities are named
  `plume…` in every geometry.** The layer plume temperature `gas_temp` is
  `plume_temp`, the name emission already used, and its self-emission
  temperature `gasE_temp` is `plumeE_temp`; the wavenumber shift `nu_shift` is
  `shift`. Renamed keys:

  | was | is |
  |---|---|
  | `fit_gas_temp` (layer), `fit_tplume` (emission) | `fit_plume_temp` |
  | `model_gas_emission` | `model_plume_emission` |
  | `fit_tprox`, `fit_tdist` | `fit_dt_prox`, `fit_dt_dist` |
  | `fit_size_aero` | `fit_r0` |
  | `fit_aero_composition` | `fit_wt` |
  | `nu_shift` | `shift` (`fit_shift` keeps its name) |

  Old configs are read with one warning listing each rename (keys in any
  section, `targets`, `sigma_prior_` keys); old results folders load with their
  parameters renamed. Results are unchanged.

- **The temperature spacing of the gas tables is a setting**:
  `*MODEL plume_temp_step` (default 10 K) and `atm_temp_step` (default 5 K),
  the largest gap between temperature nodes. Interpolating between nodes errs
  as the square of the gap; at 10 K that is about 0.03% of the optical depth
  at the strongest lines and below 0.003% in a target column. A finer step
  costs table build time and disk space, not fit time. The layer plume axis
  goes from 25 nodes (29 K apart) to 71: layer SO2 ×0.999, other columns
  unchanged; emission unchanged.
- Configs are written with values only: one header line pointing to
  `docs/CONFIG_REFERENCE.md`, then `key : value` lines. Results folders'
  `config.ini` and the examples no longer repeat each key's description; the
  reference has it. Older commented configs read as before.

### Other

- Layer: a check on the path length, the `*PATH` section: a fit window with
  `tracer : CH4` (or `N2O`) and no targets, labelled `PATH` in the results.
  After the fits, the tracer's ambient column gives the path; the summary
  reports it, with every other window fitting the tracer as a cross-check and
  ambient mixing ratios and ratio intercepts at both paths, `results_wide.csv`
  gains `tracer_path_km`, and the log warns when it is more than 20% off
  `pathlength`. It changes no fit: no plume column depends on the path. The
  live display and the inspector show no fit panel for the path window. The
  layer example has one (2880-2990 cm⁻¹); on the example data it gives
  2.00 km against the first estimate of 1.22 km, and the example now uses
  2.0 km. `GEOMETRY.path_tracer`, its first form (rc4-rc5), still works with
  a deprecation warning.
- The layer example fits `WATER` beside `H2SO4_aq` in its thermal-infrared
  window, as v2 did (docs/CONFIG_GUIDE.md section 5.3 has its effect).
- `plumeIR analyse --exclude SPECIES ...` leaves species out of the
  composition (e.g. WATER on the layer example, which falls as the plume
  rises). The composition donut no longer fails on a negative fraction: the
  species is named under it instead of drawn.
- The time series is scaled to each series' range, `(y − min)/(max − min)`,
  instead of v2's `y / max`, so a series with a large background (H2O, CO2)
  is no longer squashed against the top; the legend gives both ends.
- Removed: the sulphate acidity lookup (`plumeIR.reference.h2so4_acidity`),
  which nothing used.

## 3.0.0rc5 — 2026-11-18

- A composition analysis of finished series (`plumeIR analyse RESULTS_FOLDER`, or
  `--analyse` at the end of a run). It gives each species' ratio against a
  reference gas three ways: the run's regression line, a pooled ratio with a
  background per window, and an all-species fit. It also gives the molar and
  mass fractions, moving windows through the run, and a test of whether the
  plume holds more than one source. Errors are block-jackknife errors.
  Species fitted in the same window carry their error correlation, from fit
  covariances that runs now store (`fits.npz` format 2). Runs without them
  are analysed with independent errors.
- **Whole-spectrum preprocessing** (`*PREPROCESS`): each spectrum's additive
  background and wavenumber shift and scale, measured before the fits and
  written to `preprocess.csv`. The default, `report`, leaves the fits
  unchanged; `apply` corrects the spectra. `subtract_self` and `self_file`
  moved to this section.
- *The FOV only broadens.* A finite FOV also moves lines by ν·fov²/16; that
  displacement is no longer in the kernel and is taken up by `nu_shift`, so
  `fov` measures line width alone and is no longer tied to `nu_shift`
  (correlation in the layer SO2 and HCl windows +0.91 / +0.95 before, −0.23 /
  −0.72 after). Columns are unchanged (layer ×1.00000); fitted `fov` and
  `nu_shift` values differ from earlier runs and are not comparable with them.
- Two species fitted in the same window have correlated errors, and the
  ratio regression now uses that correlation, spectrum by spectrum, from the
  fit's covariance (stored in `fits.npz`). Pairs from different windows are
  unchanged. On the emission validation data H2SO4_aq and ash errors
  correlate at −0.71; on the layer data the pairs in one window stay below
  0.1 and nothing moves.
- A parameter the spectrum does not constrain no longer removes every error
  of its fit. When an aerosol fits to zero its size has no effect, and the
  parameter covariance could not be inverted, so SO2's error was lost too: in
  230 of 300 spectra of the emission validation data. Now only that
  parameter's error is missing. Fitted values are unchanged to the bit, and so
  are errors that were already reported.
- Aerosol size and composition fits (`fit_r0`, `fit_wt` since rc6) take True, False or
  a list of aerosols, for the whole run or per window. `results_wide.csv` carries
  the acid and water content of each acid aerosol.
- **Acid aerosols are `H2SO4_aq` and `HNO3_aq`** (were `H2SO4`, `HNO3`), with
  their parameters `r0_H2SO4_aq`, `wt_H2SO4_aq`. They are binary solutions
  of acid and water, and the old names were also gas names (`HNO3` was both).
  Old configs are read with a warning naming each rename (`plume_aero`,
  `targets`, `*DEFAULTS` fields, `sigma_prior_` keys, `*PLOT` ratios), and
  old results folders load with their results renamed; `HNO3` as a gas keeps its
  name.

## 3.0.0rc4 — 2026-11-15

- *The kernel length follows the line shape, not `fov`.* It used to be
  narrower when `fov` was held than when it was fitted (±4.9 against
  ±15 cm⁻¹ for a triangle window), so holding `fov` moved layer SO2 by 1.1%
  at the same value. The core now grows until ≤ 0.25% of the line shape lies
  outside it (triangle ±38 cm⁻¹ at 1.037 cm; NB and Hann unchanged), and a
  held `fov` uses the same length as a fitted one. Layer columns with `fov`
  fitted move ≤ 0.15%; emission ≤ 0.1%.
- *The FOV shift is exact.* It was a linear interpolation of the kernel,
  which made the line shape slightly broader at fractional-sample shifts, so
  a fitted `fov` settled where the shift is a whole number of model samples
  (0.0175 rad in the layer CO window, from any start). Now a phase factor on
  the interferogram. Layer CO and CO2 no longer split between two solutions:
  their correlation with v2 rises from 0.80 to 0.99 and the CO/SO2 and
  CO2/SO2 ratio scatter nearly halves; median columns unchanged.
- Fits are run to convergence.
- Layer: a check on the path length from an ambient gas (`path_tracer`;
  `*PATH` since rc6).

## 3.0.0rc3 — 2026-11-13

The first public preview.
