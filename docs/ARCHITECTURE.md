# plumeIR v3 — Code map

The map of the package as it is: what each part does, how a run calls it, and
where to look for a given thing. It describes the current code; what changed
from v2 is in `CHANGELOG.md`. Section 5 lists every module, and a test
(`test/test_architecture.py`) fails when a module is missing from it.

---

## 1. The pipeline in one line

```
config ─▶ spectra ─▶ preprocess ─▶ reference ─▶ forward model ─▶ fit ─▶ results ─▶ results folder ─▶ analysis
```

Every run is this sequence, and each step is one subpackage.
`plumeIR/series/prepare.py` holds the first seven steps in three short
functions: `prepare_run` (steps 1-4, and the whole-spectrum preprocessing),
`stream_run` (steps 5-6, yielding each spectrum's fits as they finish) and
`collect_run` (step 7). `plumeIR/series/run.py` is the whole run as one
library call (`run`, or `start_run` to read the fits as they come): the three
calls, then the results folder (`series/folder.py`, `series/summary.py`,
`series/fits.py`) and, on request, the composition analysis
(`plumeIR/analysis/`). Read those two first. The command line
(`plumeIR/cli/main.py`) calls `start_run` and adds the figures and the
inspector.

| Step | Subpackage | Entry point | Produces |
|---|---|---|---|
| 1. Read and check the config | `config/` | `build_from_config(path)` | typed config objects, one `ParameterSet` per active window |
| 2. Find and read spectra | `spectra/` | `load_spectra(data_config)` | `Spectrum` objects, sorted by time |
| 3. Prepare spectra | `preprocess/` | `preprocess_spectra(spectra, geometry, data, preprocess)` | self-subtracted (layer) or calibrated (emission) `Spectrum`; solar: unchanged |
| 4. Pre-compute cross-sections | `reference/` | `build_reference_for(geometry, window, ...)` | one `Reference` per window (cached on disk) |
| 5. Model a spectrum | `forward/` | `build_forward_model(reference, params, ...)` | a `ForwardModel`: parameter vector → model spectrum |
| 6. Fit | `retrieval/` | `iter_retrieval(spectra, references, ...)` | a stream of `SpectrumFits`: one `FitResult` per window, per spectrum |
| 7. Collect | `retrieval/run.py` | `collect_results(stream, ...)` | the series' `ResultsTable`: columns in molec/cm², ppm·m, g/m² |
| 8. Write | `series/` | `write_results`, `write_fits`, `write_summary` | the results folder |
| 9. Analyse | `analysis/` | `analyse_folder(results_dirs, out_dir)` | gas ratios and composition of a finished series |

Steps 1-4 happen once per run; steps 5-6 once per spectrum and window. Step 4
and the whole-spectrum preprocessing at the end of `prepare_run`
(`preprocess/products.py`, with its synthetic template) are the only steps
that call RFM (through `rfmwrapper`) or Mie code (through `mieEODG`), and the
only slow ones on a first run. Step 9 reads the results folder and never refits.

---

## 2. How a run is called

The call trees below follow each entry point down to the modules it uses.
Indentation is "calls"; `module::function` names the code.

### 2.1 `plumeIR CONFIG [--plot] [--save-plots] [--analyse] [--inspect]`

```
cli/main::main                       arguments; console log handler
└─ cli/main::run
   ├─ series/prepare::build_config  config/parser::read_config, config/paths::resolve_config_paths,
   │                                  config/builder::build_from_raw (§2.2); errors here leave no results folder
   ├─ series/run::start_run           → RunSession
   │  ├─ series/run::_check_can_run   parallel options; rfm_setup::require_rfm; solar: the solar lines
   │  ├─ series/folder::make_results_dir   <output-dir>/<config>_<time>/; run.log handler
   │  ├─ series/folder::write_resolved_config   config.ini (values only, paths resolved)
   │  ├─ series/prepare::prepare_run  (§2.3)  → RunSetup
   │  └─ series/results::SeriesResults.for_setup
   │  cli/main::_Plots                layouts/view_state::ViewState.for_run; layouts/canvas::AnalysisCanvas, with --plot / --save-plots
   ├─ for item in RunSession          series/prepare::stream_run (§2.4); SeriesResults.add(item);
   │                                  _Plots.update(), at most every --redraw-interval
   ├─ RunSession.finish
   │  ├─ series/prepare::collect_run  retrieval/run::collect_results → ResultsTable.from_fits
   │  ├─ path_tracer::tracer_report   the *PATH window's implied path (layer)
   │  ├─ series/folder::write_results     results_long.csv, results_wide.csv
   │  ├─ series/folder::write_preprocess  preprocess.csv, preprocess.npz (preprocess/archive)
   │  ├─ series/fits::write_fits      fits.npz: every fit's spectra and covariance
   │  └─ series/summary::run_summary, series/folder::write_summary   summary.txt; ratios from
   │                                  SeriesResults.final_ratios (provenance::package_versions)
   ├─ _Plots.finish                   layouts/canvas::final_figures, plotting/figure_sets::save_figures, with --save-plots
   ├─ cli/main::analyse               with --analyse (§2.6)
   ├─ cli/main::inspect               with --inspect, or when a --plot window is still open (§2.5)
   └─ RunSession.close                detaches the run.log handler
```

A run stopped with Ctrl-C keeps what finished: the stream is closed, the
tables and `fits.npz` are written, the analysis is skipped, exit status 130.

`--preprocess-only` stops after `prepare_run`: it writes `preprocess.csv`,
`preprocess.npz` and a summary (`series/summary::preprocess_summary`), and with
`--save-plots` the preprocessing figures (`plotting/preprocess.py`); nothing
is fitted.

### 2.2 The config: `config/builder::build_from_raw`

```
config/parser::normalise             typed values; migrate_moved_keys, migrate_species_names
config/paths::resolve_config_paths   ~, $VAR, relative to the config, RFM's atm folder
config/validator::validate           per-key checks from config/keys::KEYS, then cross-key rules
build_data_config, build_model, build_geometry, build_retrieval, build_preprocess
                                     → config/objects (frozen dataclasses)
for each active *FITn / *PATH:
   build_fit_window                  → FitWindowConfig
   build_parameter_set               → parameters/parameter::ParameterSet
                                       (defaults from standards, *DEFAULTS, ILS and temperatures)
```

### 2.3 Before the fits: `series/prepare::prepare_run`

```
series/prepare::warn_experimental
spectra/discovery::load_spectra      discover_spectra → spectra/spectrum::read_spectrum
                                     (read_midac via spectra/spc, read_bruker); sorted by time
                                     none found → explain_no_spectra names the key
preprocess::preprocess_spectra
   layer:    preprocess/layer::preprocess_layer        self spectrum subtracted, clipped
   emission: preprocess/emission::preprocess_emission  blackbody calibration to radiance
                                                       (preprocess/drift for slow drift)
   solar:    spectra unchanged; then preprocess/sun_fraction::measure_sun_fraction
             and preprocess/sun::observe_sun   elevation per spectrum; dim or low-sun spectra dropped
atmosphere::prepare_profile          *GEOMETRY sounding (emission, solar): the profile of the day
spectra/spectrum::resolve_instrument_ils               max_opd and apodisation from the files
atmosphere/column::dry_air_column    solar: for Xgas
for each window: reference::build_reference_for
   layer:    reference/reference::build_reference
   emission: reference/emission_reference::build_emission_reference
                                     + AtmLayerLUT (reference/atm_lut), one RFM *LEV run per H2O node
   solar:    reference/solar_reference::build_solar_reference
                                     + SlantODTable (reference/slant_table), the solar lines (reference/solar_spectrum)
      gas tables:     reference/gas_lut::GasLUT.load_or_compute       RFM, cached
      aerosol tables: reference/aero_lut::AerosolLUT.build_1d / build_h2so4_2d   mieEODG, cached
preprocess/products::preprocess_products       the whole-spectrum preprocessing (layer and emission)
   preprocess/template::build_template         synthetic ambient + plume spectrum (RFM, cached)
   preprocess/background::measure_background   additive background from the opaque bands (layer)
   preprocess/registration::fit_registration   wavenumber shift and scale by cross-correlation
                                               (layer: with the template; emission: with the
                                               reference's clear-sky model)
   preprocess/envelope::envelope               hull peak, relative scale
   report: measured and written; apply: the spectra the windows fit are corrected
→ RunSetup
```

### 2.4 One spectrum's fits: `retrieval/run::iter_retrieval`

Serial, or a spawn process pool across spectra (`--parallel`); either way
each spectrum goes through `fit_windows`, windows in config order:

```
retrieval/run::fit_windows
for each window:
   _staged_temps                      plume_temp / atm_temp from an earlier window (plume_temp_from, atm_temp_from)
   Spectrum.trim(wn_start, wn_stop)
   _seed_polynomial                   poly0 from this spectrum's level
   forward/factory::build_forward_model
      → forward/layer::LayerForwardModel | forward/emission::EmissionForwardModel | forward/solar::SolarForwardModel
   backend.fit(forward, params, y)    retrieval/nlls::NonLinearLeastSquares (default) or retrieval/oe::OptimalEstimation
      each call of the forward model:
         model_highres(p)             optical depths: GasLUT.query, AerosolLUT.query (forward/base::gas_optical_depth),
                                      the background polynomial (forward/base::build_background_poly)
         forward/ils::make_ils        the line shape at this fov, max_opd
         forward/base::apply_ils      convolution, then apply_shift_offset onto the measurement grid
   → retrieval/results::FitResult    values, errors, covariance, measured and model spectra, R²
→ SpectrumFits (one per spectrum; index = input order)
```

### 2.5 `plumeIR RESULTS_FOLDER --inspect`

```
cli/main::inspect
└─ layouts/inspector::Inspector.from_results_dir
   └─ series/results::load_results   (ViewState.for_finished: the first spectrum selected)
      └─ series/folder::read_results_folder   config.ini (rebuilt, input files not checked), results_long.csv,
                                              fits.npz (series/fits::read_fits)
   InspectOptions.apply                    --ratios, --series, --regression, --where, --from, --to, --color-by
                                           → SeriesResults.track_ratios; ViewState.with_series / with_filter / with_color
   AnalysisCanvas in its whole-series form; ←/→, PgUp/PgDn, Home/End, clicks → ViewState.select (a new view) → redraw
```

Nothing is refitted and no reference is built. A folder without `fits.npz`
(written before 2026-11-12) cannot be inspected.

### 2.6 `plumeIR RESULTS_FOLDER --analyse`, `plumeIR analyse RESULTS_FOLDER [...]`

```
cli/main::analyse  (or cli/analyse::main for "plumeIR analyse", with options)
└─ cli/analyse::run_analysis(results_dirs, out_dir)
   ├─ analysis/report::analyse_folder                  the tables and the summary
   │  analysis/report::analyse_series
   │  ├─ series/folder::read_results_folder(require_fits=False)   fits.npz optional: without it, errors independent
   │  ├─ analysis/data::composition_table             columns, backgrounds by gas class, error correlation
   │  ├─ analysis/xgas::xgas_table, apply_xgas         solar: Xgas, out of plume, background, ΔX (results_wide.csv)
   │  └─ analysis/report::analyse_table
   │     ├─ analysis/components::composition, moving_composition, rank_table   (analysis/mlpca::fit_components)
   │     └─ analysis/ratios::series_ratios, pooled_ratio, moving_ratio, window_spread   (regression::york_fit_grouped)
   ├─ analysis/report::write_analysis               ratios.csv, moving_composition.csv, rank.csv, analysis.txt, xgas.csv
   ├─ plotting/figure_sets::analysis_figures, layouts/overview::overview_figures
   └─ --view: layouts/overview::AnalysisView        the overview in a window: AnalysisWindows and an OverviewState
```

At the end of a run, `--analyse` writes into `RESULTS_FOLDER/analysis/` with the
default settings; `plumeIR analyse` takes the options and several folders.
From Python, `run(config, analyse=True)` writes the tables and the summary
(no figures) and keeps the analysis as `results.analysis`.

### 2.7 The smaller commands

`cli/main::main` hands these to their own modules:

| Command | Module |
|---|---|
| `plumeIR plot RESULTS_FOLDER ...` | `cli/plot.py`: `series/folder::read_results_folder`, `quantities::QuantityTable`, `selection::select_spectra`, `plotting/scatter.py`, `plotting/series.py` |
| `plumeIR sun CONFIG` | `cli/sun.py` → `series/sun_check::check_solar_config`: `series/prepare::prepare_spectra` and the sun per spectrum, no references, no fits |
| `plumeIR sounding ...` | `cli/sounding.py` → `atmosphere::find_sounding`, `merge_sounding` |
| `plumeIR example-data ...` | `cli/example_data.py` → `example_data::fetch_example_data` |

### 2.8 From Python

The public names are loaded on first use from `plumeIR` (`import plumeIR`
stays light and imports no matplotlib); `docs/USAGE.md` ("From Python") is
the user's version of this section.

```python
import plumeIR

res = plumeIR.run("my.ini")                       # the whole run; writes the results folder
res = plumeIR.run("my.ini", save=False)           # the same, in memory only
res.column("SO2"); res.final_ratios(); res.table  # SeriesResults

session = plumeIR.start_run("my.ini")             # the fits as they come, as the CLI reads them
for item in session:                              # one SpectrumFits per spectrum
    ...                                           # session.stop() ends it early
res = session.finish()
session.close()

res = plumeIR.load_results("plumeIR_results/my_20261210-120000")   # reopened; no input files needed

cfg = plumeIR.build_config({"DATA": {...}, "GEOMETRY": {...}, "FIT0": {...}})
setup = plumeIR.prepare_run(cfg)                  # references and parameters
fits = plumeIR.fit_spectrum(spectrum, setup)      # {window: FitResult}
```

They live in `series/run.py` (`run`, `start_run`), `series/results.py`
(`load_results`, `SeriesResults`) and `series/prepare.py` (`build_config`,
`prepare_run`, `fit_spectrum`, and the steps below the run: `stream_run`,
`collect_run`).

The plots are `plumeIR.plotting.plot_*` (`plot_fit`, `plot_ratio`,
`plot_series`, `plot_spectrum`, the analysis, Xgas and preprocessing plots):
each takes library data and `ax=None`, creates a `matplotlib.figure.Figure`
without pyplot when given no axes, and returns `(fig, ax)`. The figure sets
(`run_figures`, `analysis_figures`, `preprocess_figures`, `xgas_figures`,
`ratio_figures`) return `{file name: Figure}`; `save_figures` writes one. The
layouts (`layouts/`) are the command line's windows and are not needed from a
script.

---

## 3. Rows are steps, columns are geometries

The three measurement geometries share the pipeline and differ in three steps.
To work on one geometry, read its column:

| Step | Layer (transmission) | Emission (sky) | Solar (occultation) |
|---|---|---|---|
| preprocess | `preprocess/layer.py` | `preprocess/emission.py` | `preprocess/sun_fraction.py`, `preprocess/sun.py` |
| whole-spectrum preprocessing | template, background, registration, envelope | registration (against the clear-sky model), envelope | none |
| reference | `reference/reference.py` | `reference/emission_reference.py`, `reference/atm_lut.py` | `reference/solar_reference.py`, `reference/slant_table.py`, `reference/solar_spectrum.py` |
| forward | `forward/layer.py` | `forward/emission.py` | `forward/solar.py` |
| path check (`*PATH`) | `path_tracer.py` | not defined | not defined |
| status | **supported** | **supported** (absolute radiance) | **supported** for plume columns and ratios in mid-infrared windows; the rest experimental |

Everything else is shared by all three.

---

## 4. The objects that carry a run

| Object | Defined in | Made by | What it is |
|---|---|---|---|
| `DataConfig`, `ModelConfig`, `LayerGeometry` / `EmissionGeometry` / `SolarGeometry`, `PreprocessConfig`, `Retrieval`, `FitWindowConfig`, `PlotConfig` | `config/objects.py` | `config/builder.py` | the config, typed and validated. Frozen; no file I/O. A `FitWindowConfig` with `is_path` is the `*PATH` window |
| `Key` | `config/keys.py` | `KEYS` | one config key: type, unit, default, limits, geometries, help |
| `Parameter`, `ParameterSet` | `parameters/parameter.py` | `config/builder.py` | what is fitted: value, bounds, free or fixed, reference column. Immutable |
| `Species` | `species.py` | the registry | one gas or aerosol: formula, molar mass, phase; for an aerosol its type, refractive index source, components |
| `Spectrum` | `spectra/spectrum.py` | `spectra/` readers | one measurement: wavenumber, values, time, file, type, instrument line-shape fields |
| `Reference` (holding `GasLUT`, `AerosolLUT`, `AtmLayerLUT`) | `reference/` | `build_reference_for` | pre-computed optical depths and radiances for one window. Immutable, cached |
| `RunSetup` | `series/prepare.py` | `prepare_run` | everything before the first fit: config objects, references, preprocessed spectra, the preprocessing report |
| `PreprocessReport` | `preprocess/products.py` | `preprocess_products` | the whole-spectrum preprocessing: modes, per-spectrum table, notes |
| `ForwardModel` (`LayerForwardModel`, `EmissionForwardModel`, `SolarForwardModel`) | `forward/` | `build_forward_model` | a callable: parameter vector → model spectrum. Knows nothing about fitting |
| `ILSKernel` | `forward/ils.py` | `make_ils` | the instrument line shape |
| `FitResult` | `retrieval/results.py` | the backends (`nlls.py`, `oe.py`) | one fit: values, errors, covariance, model and measured spectra, R² |
| `SpectrumFits` | `retrieval/run.py` | `iter_retrieval` | one item of a run's stream: a spectrum, its index and its fits, one per window |
| `ResultsTable` | `retrieval/results.py` | `ResultsTable.from_fits` | all fits of a run as one pandas table, with unit conversions |
| `PathReport` | `path_tracer.py` | `tracer_report` | the path check: implied path per window, ambient VMRs at both paths |
| `SeriesResults` | `series/results.py` | `run`, `RunSession.finish`, `load_results`; `for_setup` + `add` | a series' target columns, errors, error correlations, backgrounds, ratio lines and fits, live or reopened. No matplotlib |
| `RunSession` | `series/run.py` | `start_run` | a run in progress: iterate for the fits, `stop`, `finish`, `close` |
| `ViewState` | `layouts/view_state.py` | `ViewState.for_run(results, plot)`, `for_finished(results, plot)`; changed by `select`, `with_color`, `with_filter`, `with_series`, `dataclasses.replace` | frozen: what a layout shows of a `SeriesResults` (scroll, regression, colour, series, filter, the selected spectrum and the one whose fits are shown); a layout keeps a `(results, view)` pair and replaces the view on every change |
| `StoredResults`, `FitArchive`, `StoredFit` | `series/folder.py`, `series/fits.py` | `read_results_folder`, `read_fits` | a results folder reopened: config, table, every stored fit |
| `CompositionTable` | `analysis/data.py` | `composition_table` | a series' columns, errors, backgrounds and error correlations, for the analysis |
| `SeriesAnalysis`, `AnalysisSettings` | `analysis/report.py` | `analyse_series` | one series' ratios, composition, moving composition and rank |
| `XgasTable`, `XgasTrace`, `XgasSettings` | `analysis/xgas.py` | `xgas_table` | a solar series' Xgas per gas and window, out-of-plume selection, background in time, ΔX |

Two rules hold throughout: these objects are **not modified after creation**
(a fit returns a new `FitResult`, it never edits parameters), and the
**optimizer never knows the geometry** (it only sees the `ForwardModel`
callable).

---

## 5. Every module

`test/test_architecture.py` checks that every module of `plumeIR/` appears
here.

**Top level**

| Module | Holds |
|---|---|
| `__init__.py` | the version, a `NullHandler` on the `plumeIR` logger |
| `__main__.py` | `python -m plumeIR`: calls `cli/main.py` |
| `path_tracer.py` | the path check from the `*PATH` window's ambient tracer (layer): `tracer_report` |
| `species.py` | the species registry: phase, formula, molar mass, elements; aerosol type, refractive-index source, components, density rule |
| `constants.py` | views of the registry (`RFM_GASES`, `POSSIBLE_AEROSOLS`, `WEIGHTS`), display names, colours and colour-map names (no plotting import), spectral window presets |
| `standards.py` | default values: species concentrations and sizes, ILS and temperature bounds, LUT node grids. Read-only |
| `labels.py` | display names and units of species, parameters and per-spectrum series |
| `quantities.py` | `QuantityTable`: any per-spectrum quantity by name (`SO2`, `FIT3_atm_temp`, `tracer`), for colours, axes and conditions |
| `selection.py` | `select_spectra`: the spectra that meet conditions (`FIT0_R2>0.9`) and a time range |
| `segments.py` | pauses in the acquisition (a step over 5× the rolling median of the steps before it, judged on every acquired spectrum) and the segments they bound; `line_breaks`, where a line joining drawn spectra stops |
| `units.py` | unit conversions (column ↔ concentration, ppm·m, g/m²) |
| `physics.py` | Planck radiance and brightness temperature |
| `ephemeris.py` | solar position (true topocentric elevation, azimuth, semidiameter) from UTC time and site, for the solar geometry; standard refraction for reporting; the visible-fraction ranges (`VISIBLE_RANGES`, `visible_range`) |
| `regression.py` | straight line with errors in both coordinates, York et al. (2004): `york_fit`, `york_fit_grouped`; the gas-ratio lines `fit_ratio` (ODR, the default, solved by `york_fit`; Siegel; Theil-Sen), `RatioFit`, `REGRESSION_NAMES` |
| `exceptions.py` | `PlumeIRError` and its subclasses: `ConfigError`, `ReferenceComputationError`, `SpectrumIOError`, `FitError`, `ResultsFolderError` |
| `rfm_setup.py` | the RFM start-up check (`require_rfm`) |
| `example_data.py` | the example datasets (`DATASETS`: release asset, SHA-256, folder) and `fetch_example_data`, which downloads, checks and unpacks one |
| `provenance.py` | installed versions and git commits of plumeIR, rfmwrapper and mieEODG, for `summary.txt` |

**`series/`** — running a series and its results; no matplotlib

| Module | Holds |
|---|---|
| `series/prepare.py` | `build_config` (a config file or dict, validated: `RunConfig`); the run's steps (`prepare_run`, `stream_run`, `collect_run`), `fit_spectrum` for one spectrum, warnings for experimental options |
| `series/folder.py` | the results folder: resolved config, CSVs, preprocessing files; `read_results_folder` and `read_quantities` to reopen one |
| `series/summary.py` | `summary.txt`: `run_summary`, `preprocess_summary` |
| `series/fits.py` | `fits.npz`: `write_fits`, `FitArchive`, `StoredFit` |
| `series/names.py` | the file and folder names of a results folder |
| `series/run.py` | the run as a library call: `run`, `start_run`, `RunSession` (iterate, `stop`, `finish`, `close`); the run's log handler; the analysis after a run (`analyse=True`) |
| `series/results.py` | `SeriesResults`: a series' target columns, errors, error correlations, backgrounds, ratio lines (`final_ratios`) and fits, live or reopened; `load_results` |
| `series/sun_check.py` | `check_solar_config`: a solar config against its spectra (times, sun elevation, sun fraction, the solar lines) before fitting |

**`cli/`** — the command line: arguments in, library calls out

| Module | Holds |
|---|---|
| `cli/__init__.py` | the package |
| `cli/main.py` | `plumeIR CONFIG` and `plumeIR RESULTS_FOLDER`: arguments, the console log, the live figures (§2.1), `inspect`, `analyse`; hands the other commands to their modules |
| `cli/analyse.py` | `plumeIR analyse`: options, `run_analysis` (`analysis/report::analyse_folder` and the figures) |
| `cli/plot.py` | `plumeIR plot`: plots of a finished series |
| `cli/sun.py` | `plumeIR sun`: prints `series/sun_check::check_solar_config` |
| `cli/sounding.py` | `plumeIR sounding`: fetch (and merge) the sounding a run would use |
| `cli/example_data.py` | `plumeIR example-data`: list or fetch the example datasets |

**`config/`** — the config file, from text to objects

| Module | Holds |
|---|---|
| `config/keys.py` | the key catalogue `KEYS` (one `Key` per key), name patterns, section descriptions, `PATH_SECTION` |
| `config/parser.py` | `read_config`, `write_config` (values only), `normalise`, migration of moved keys and renamed species |
| `config/paths.py` | resolution of path-valued keys (`resolve_config_paths`) |
| `config/validator.py` | `validate`: per-key checks from the catalogue, then cross-key rules (targets, dual gases, temperatures passed between windows, `*PATH`) |
| `config/builder.py` | `build_from_config`, `build_from_raw`: config objects and one `ParameterSet` per window |
| `config/objects.py` | the frozen config dataclasses |
| `config/keydoc.py` | `docs/CONFIG_REFERENCE.md`, generated from the catalogue (`python -m plumeIR.config.keydoc`) |

**`parameters/`**

| Module | Holds |
|---|---|
| `parameters/parameter.py` | `Parameter`, `ParameterKind`, `ParameterSet` |

**`spectra/`** — finding and reading files

| Module | Holds |
|---|---|
| `spectra/discovery.py` | `discover_spectra`, `load_spectra`, `explain_no_spectra`; sorting by acquisition time, reference files (blackbodies, self, clear) |
| `spectra/spectrum.py` | `Spectrum`; `read_spectrum`, `read_midac`, `read_bruker`; `resolve_instrument_ils` |
| `spectra/spc.py` | the `.spc` (GRAMS) file reader, no dependency |
| `spectra/timing.py` | `assign_utc_times`: `time_utc` from the recorded times and `*DATA utc_offset` / `clock_offset_s` (Bruker OPUS writes UTC) |

**`preprocess/`** — spectra before the fits

| Module | Holds |
|---|---|
| `preprocess/__init__.py` | `preprocess_spectra`: the geometry's preprocessing |
| `preprocess/layer.py` | self-spectrum subtraction and clipping (layer) |
| `preprocess/emission.py` | blackbody calibration to radiance (emission) |
| `preprocess/drift.py` | `DriftingSpectrum`: slow drift of a reference (self, blackbody, clear) |
| `preprocess/products.py` | `preprocess_products`: the whole-spectrum preprocessing of a series, report or apply |
| `preprocess/template.py` | the synthetic template spectrum (ambient path and plume, RFM, cached) |
| `preprocess/background.py` | the additive background from the opaque bands (layer) |
| `preprocess/registration.py` | the wavenumber shift and scale by cross-correlation with the template |
| `preprocess/envelope.py` | hull peak and relative scale of a whole spectrum |
| `preprocess/archive.py` | `preprocess.npz`, what the preprocessing plots draw |
| `preprocess/sun.py` | `observe_sun`: the sun per solar spectrum (ephemeris elevation, its uncertainty from pointing, `min_elev`) |
| `preprocess/sun_fraction.py` | `measure_sun_fraction`: how much of the sun each spectrum saw, per range, and which to skip or mark |

**`reference/`** — what is pre-computed per window

| Module | Holds |
|---|---|
| `reference/__init__.py` | `build_reference_for`: the geometry's reference builder |
| `reference/reference.py` | `Reference`; `build_reference` (layer); the reference cache key and schema version |
| `reference/emission_reference.py` | `build_emission_reference`: atmospheric layers from one RFM `*LEV` run per H2O node |
| `reference/solar_reference.py` | `build_solar_reference`: a slant table per ambient gas, plume tables (solar) |
| `reference/slant_table.py` | `SlantODTable`: slant optical depth against solar elevation from RFMwrapper's upward ray (or plane-parallel), a priori slant and vertical columns, cached |
| `reference/solar_spectrum.py` | the solar line spectrum (a user-supplied atlas): reader and cell average onto the model grid |
| `reference/gas_lut.py` | `GasLUT`: optical depth tables over temperature (and VMR, for a continuum gas), from RFM, cached |
| `reference/aero_lut.py` | `AerosolLUT`: extinction and absorption tables over size (and composition), from mieEODG, cached |
| `reference/atm_lut.py` | `AtmLayerLUT`: radiance, optical depth and effective temperature of one atmospheric layer over H2O scaling (emission) |

**`atmosphere/`** — the profile adjusted to the day (`*GEOMETRY sounding`) and to the measurements at the observer (`obs_*`, `obs_log`)

| Module | Holds |
|---|---|
| `atmosphere/__init__.py` | `prepare_profile` (called by `prepare_run`: builds the profile, replaces `atm_path`), `ProfileRecord` for `summary.txt`, `series_time` |
| `atmosphere/sounding.py` | `Sounding`; `read_sounding` for the University of Wyoming CSV and text list; H2O from the dew point |
| `atmosphere/profile.py` | hydrostatic heights (virtual temperature, normal gravity); `merge_sounding`, `adjust_to_observer`, `extend_to`; `write_profile` (content-hashed `.atm`) |
| `atmosphere/column.py` | `dry_air_column`: the dry-air column above the observer for Xgas (`obs_pres` or the profile, mass-weighted gravity; per spectrum from a logged pressure) |
| `atmosphere/observer.py` | the measurements at the observer: `read_observer_log` (`obs_log`), `resolve_observer` (single value or the log's median, for the builder), `observe` (each spectrum's `ObserverReading`), `readings_table` (the `obs_*` columns of `results_wide.csv`), `summary_lines` (source, spread, the opaque-band check) |
| `atmosphere/fetch.py` | `find_sounding`: the archive's list of launches, nearest station and time, retries, download cache |

**`forward/`** — parameters to model spectrum

| Module | Holds |
|---|---|
| `forward/base.py` | `ForwardModel`; `apply_ils`, `apply_shift_offset`, `gas_optical_depth`, `build_background_poly` |
| `forward/factory.py` | `build_forward_model`: the geometry's forward model |
| `forward/layer.py` | `LayerForwardModel` (and the transmittance variant) |
| `forward/emission.py` | `EmissionForwardModel`: the 2-layer radiance with a plume between |
| `forward/solar.py` | `SolarForwardModel`: solar lines × transmittance at the spectrum's solar elevation |
| `forward/ils.py` | the instrument line shape (`make_ils`, `ILSKernel`, `core_support`, `kernel_trim_fov`, `broad_kernel_args` for the optional broad component) |

**`retrieval/`** — the fits

| Module | Holds |
|---|---|
| `retrieval/run.py` | `iter_retrieval` (serial or parallel, stoppable), `fit_windows` (one spectrum's windows), `_staged_temps`, `collect_results`, `run_retrieval` |
| `retrieval/nlls.py` | `NonLinearLeastSquares` (`scipy.optimize.least_squares`), the default backend |
| `retrieval/oe.py` | `OptimalEstimation` (pyOptimalEstimation) |
| `retrieval/results.py` | `FitResult`, `ResultsTable`, `r_squared` |

**`analysis/`** — composition of finished series

| Module | Holds |
|---|---|
| `analysis/__init__.py` | the package |
| `analysis/report.py` | `analyse_folder` (analyse and write), `analyse_series`, `analyse_table`, `write_analysis`, `analysis_summary`; the pooled ratio as an option |
| `analysis/data.py` | `composition_table`: columns, backgrounds by gas class, error correlations |
| `analysis/ratios.py` | `moving_ratio`, `series_ratios`, `pooled_ratio`, `window_spread`, jackknife errors |
| `analysis/change.py` | `ratio_change`: whether a ratio changes along a series (window test, trends with time and plume level, a verdict) |
| `analysis/components.py` | the all-species composition: `composition`, `moving_composition`, `rank_table`, molar and mass fractions, their formal errors (`species_scatter`) |
| `analysis/mlpca.py` | the weighted low-rank fit (`fit_components`, `fit_offsets`), with correlated errors; the rank-1 ratio covariance (`ratio_covariance`) |
| `analysis/windows.py` | `AnalysisWindows`: an analysis read one moving window at a time (lines, points, fractions, title, summary), the numbers of the overview; `plus_minus` |
| `analysis/xgas.py` | solar Xgas and ΔX: `xgas_table`, `apply_xgas` (mask, airmass term, `xgas` background in the composition table), `write_xgas`, `xgas_summary` |

**`plotting/`** — figures, never computing results

| Module | Holds |
|---|---|
| `plotting/time_axis.py` | time axes: clock or elapsed, broken at gaps |
| `plotting/fit.py` | `plot_fit(fit)`: one window's fit (spectrum, model, background, residual) from a `FitResult` or `StoredFit`; `FitPlot`, the same held for `update(fit)`; `window_titles`, `continuum_label` |
| `plotting/ratio.py` | `plot_ratio(results, y, x)`: one ratio of a `SeriesResults` (points, errors, regression, intercept, ambient), choices as arguments (`keep`, `highlight`, `color_by`, `regression`); `RatioPlot`, the same held for `update(results, ...)`; `ratio_colors`, `ratio_scope`, `ratio_legend_handles` |
| `plotting/quantity_plots.py` | `PlotOptions`, `fit_line`, `same_units`: what the plots of a finished series share |
| `plotting/scatter.py` | `plot_scatter(x, y)`: any two quantities; the drawing every scatter shares (`draw_points`, `draw_faint`, `draw_fit_line`) |
| `plotting/series.py` | `plot_series`: any quantities against time, one panel each (`draw_series_panel`), or on one axis scaled to their ranges (`ScaledSeriesPlot`, the canvas); `default_series`, `series_panels` |
| `plotting/coloring.py` | `point_colors`, `add_colorbar`: points coloured by a `Quantity` (`color_by`) |
| `plotting/spectrum.py` | `plot_spectrum(spectrum, ax)` |
| `plotting/style.py` | the plot style (`STYLE`, `style_context`, `apply_style`), colours (`discrete_colors`, `lighten`, `MARKERS`), `new_figure`, `save_figure`, `add_top_axis`, colour maps from their names (`resolve_cmap`, `gas_cmap`); the plotting package's leaf: imports only numpy, matplotlib and `constants` |
| `plotting/preprocess.py` | the whole-spectrum preprocessing plots and `preprocess_figures` |
| `plotting/analysis.py` | drawing of the moving-ratio and window figures of the analysis |
| `plotting/moving_ratios.py` | `ratio_figures`: the moving-ratio figures of a composition table, with their colours |
| `plotting/xgas.py` | Xgas against time and ΔX against the plume gas (`xgas_figures`) |
| `plotting/components.py` | composition donut, stacked fractions, rank |
| `plotting/analysis_report.py` | `analysis_figures`: the figures of `plumeIR analyse` besides the overview pages; `series_folder` |
| `plotting/figure_sets.py` | the figure sets, `{file name: Figure}`, built only from plot functions: `run_figures`, `analysis_figures`, `ratio_figures`, `preprocess_figures`, `xgas_figures`; `save_figures` writes any of them |

**`layouts/`** — figures assembled from several plots and kept current; nothing below imports them

| Module | Holds |
|---|---|
| `layouts/__init__.py` | the layouts: figures assembled from several plots and kept current (step 5) |
| `layouts/canvas.py` | `AnalysisCanvas` (the live window and saved canvas); its panels `TimeSeriesPanel` and `RatioPanel` (a `ScaledSeriesPlot` and a `RatioPlot` driven by a `SeriesResults` and a `ViewState`; a module of their own, panels, until step 4g); `canvas_figure` (`canvas.png`), `final_figures` (what `--save-plots` writes at the end: the canvas and `run_figures`) |
| `layouts/inspector.py` | `Inspector`: the canvas stepped through a finished series |
| `layouts/view_state.py` | `ViewState` (frozen): what a layout shows of a series' results: scroll, regression, colour, series, filter, the selected spectrum; replaced on every change |
| `layouts/overview.py` | `AnalysisView`: the analysis on one page (`--view`); `overview_figures` (`overview.png`) |
| `layouts/overview_state.py` | `OverviewState` (frozen): the window the overview shows, replaced on every change |

**`gui/`** — a stub; the GUI is not written yet (section 8).

---

## 6. Where do I look for…

| Question | File |
|---|---|
| How do I use the command line, and what does it write? | `docs/USAGE.md` |
| How do I write a config? | `docs/CONFIG_GUIDE.md`, and the three configs in `examples/` (the guide shows them in full) |
| What does a config key mean / what are its defaults? | `docs/CONFIG_REFERENCE.md`, generated from `config/keys.py` by `python -m plumeIR.config.keydoc docs/CONFIG_REFERENCE.md`; per-species priors and fit bounds in `standards.py`. A written config carries values only |
| How do I add a config key? | one `Key` in `config/keys.py`, a field in the dataclass in `config/objects.py` (default `default(...)`), regenerate the reference; the parser, per-key checks and the builder follow. A rule involving several keys goes in `config/validator.py` |
| Why was my config rejected? | `config/validator.py` |
| How are relative paths in a config resolved? | `config/paths.py` |
| How is a file's time stamp read? | `spectra/spectrum.py` (readers), `spectra/discovery.py` (sorting) |
| Why were no spectra found? | `spectra/discovery.py` (`explain_no_spectra` names the rule that removed every file) |
| How are emission spectra calibrated to radiance? | `preprocess/emission.py` |
| How is instrument drift handled? | `preprocess/drift.py` |
| The whole-spectrum preprocessing (`*PREPROCESS background / registration`)? | `preprocess/products.py`, called at the end of `series/prepare.py::prepare_run` (§2.3); plots in `plotting/preprocess.py` |
| Which RFM runs are made, and how are they cached? | `reference/gas_lut.py`, `reference/emission_reference.py`, `reference/slant_table.py`, `preprocess/template.py`; the reference cache key is `reference/reference.py::_reference_cache_key` |
| Aerosol optical properties? | `reference/aero_lut.py` (wraps `mieEODG`) |
| The radiative transfer equation of a geometry? | `forward/<geometry>.py`, `model_highres` and `__call__` |
| The instrument line shape? | `forward/ils.py`, applied in `forward/base.py::apply_ils` |
| How the fit itself runs? | `retrieval/run.py::fit_windows` (§2.4), `retrieval/nlls.py` (default), `retrieval/oe.py` |
| A gas in both roles (`{GAS}_atm` + `{GAS}`)? | `config/objects.py` (`FitWindowConfig.atm_name`, `uses_2d`), `reference/reference.py`, `reference/solar_reference.py`, `forward/layer.py`, `forward/solar.py` |
| A temperature passed between windows (`plume_temp_from`, `atm_temp_from`)? | checked in `config/validator.py::_check_temp_from`, held fixed by `config/builder.py`, set per spectrum in `retrieval/run.py::_staged_temps` |
| The path-length check (`*PATH`)? | parsed as a window (`config/parser.py`, `config/keys.py::PATH_SECTION`), checked in `config/validator.py::_check_path_tracer`, reported by `path_tracer.py`, left out of the fit panels by `layouts/canvas.py` |
| Serial vs parallel fitting? How is a run stopped? | `retrieval/run.py` (`iter_retrieval`) |
| What does a run write, and where? | `series/folder.py`, `series/summary.py`, `series/fits.py`, called by `series/run.py` (§2.1) |
| Gas ratios shown during a run? | `*PLOT` (`PlotConfig`); `series/results.py` (`SeriesResults.ratio_fit`, `final_ratios`); the lines in `regression.py` (`fit_ratio`) |
| Gas ratios and composition of a finished series? | `analysis/` (§2.6); the method in its module docstrings |
| The live window, saved figures, the inspector? | `layouts/canvas.py` (layout, with its panels), `plotting/fit.py`, `plotting/ratio.py`, `plotting/series.py`, `layouts/inspector.py`; flags in `cli/main.py` |
| Plots of a finished series? | `cli/plot.py` (the command), `plotting/scatter.py` and `plotting/series.py` (the drawing) |
| How do I draw a spectrum? | `plotting/spectrum.py` (`plot_spectrum(spectrum, ax)`) |
| Plot style, colours? | `plotting/style.py` (`STYLE`, `style_context`, `discrete_colors`, `lighten`, `gas_cmap`) |
| Unit conversion of results? | `retrieval/results.py`, `units.py` |
| Why a design is the way it is? | the module docstrings, and `CHANGELOG.md` for what changed from v2 and by how much |

---

## 7. Dependency direction

**The rule (2026-12-09): plumeIR is a Python package first, a command line
second, a GUI third.** Everything a run, an inspection or an analysis does is
a library function; the command line parses arguments and calls those
functions; every reported number is computed without a plotting import; plot
functions take library data and optional axes and return `(fig, ax)`. The
target layers, each importing only from those before it: core → `series/`
(runs, results folders, accumulated results) → `plotting/` → `layouts/`
(canvas, inspector, analysis overview) → `cli/` → `gui/`.
`test/test_layering.py` fails on any import against that order; since
2026-12-11 there are none.

What each part imports from the rest of plumeIR (measured from the code,
2026-11-18; the command line, `series` and `analysis` rows 2026-12-10, `layouts` 2026-12-12). There are no cycles between modules; read the table from the
bottom up for the order in which the parts build on each other.

| Part | Imports |
|---|---|
| `cli` (the client; `__main__` only calls it) | `layouts`, `series`, `analysis`, `plotting`, `quantities`, `selection`, `labels`, `config`, `preprocess`, `retrieval`, `regression`, `atmosphere` (`plumeIR sounding`), `example_data` |
| `layouts` (canvas, inspector, analysis overview) | `plotting`, `series`, `analysis`, `quantities`, `selection`, `labels`, `config`, `spectra`, `constants` |
| `plotting` | `series`, `analysis`, `quantities`, `selection`, `labels`, `retrieval`, `preprocess`, `spectra`, `config`, `regression`, `physics`, `units`, `constants` |
| `series` and `analysis` (one layer) | each other; `path_tracer`, `quantities`, `preprocess`, `reference`, `retrieval`, `spectra`, `config`, `atmosphere`, `ephemeris`, `regression`, `standards`, `units`, `constants`, `species`, `provenance`, `rfm_setup` |
| `path_tracer` | `retrieval`, `units` |
| `atmosphere` | rfmwrapper to read the climatology |
| `preprocess` | per spectrum (`layer`, `emission`, `drift`): `spectra`, `config`; whole spectrum (`products`, `template`, `registration`): also `forward`, `reference`, `retrieval`, `physics` |
| `retrieval` | `forward`, `parameters`, `spectra`, `config`, `units`, `constants`, `species` |
| `forward` | `reference`, `parameters`, `config`, `physics` |
| `reference` | `parameters`, `config`, `physics`, `standards`, `units`, `constants`, `species` |
| `config` | `parameters`, `standards`, `units`, `constants`, `species` |
| `spectra` | `constants` |
| `rfm_setup` | `exceptions` |
| `example_data` | `exceptions` |
| `units` | `constants` |
| `constants` | `species` |
| leaves | `species`, `standards`, `physics`, `regression`, `exceptions`, `provenance`, `parameters` |

(Every part may also import `exceptions`.)

- The whole-spectrum preprocessing builds a model spectrum with the line
  shape and the references, so it sits above `forward`, `reference` and
  `retrieval`; the per-spectrum preprocessing sits just above `spectra`.
- `analysis` computes from results folders (through `series`) without drawing;
  `plotting` imports it for its figures; `series/results.py` imports
  `analysis/data::ambient_column` for the ratio backgrounds.
- `spectra` never imports `plotting`. Nothing in the library imports a
  client.

---

## 8. Clients: the command line and the GUI

The library computes; **clients** decide what to show and where. The command
line is the client that exists; a GUI (`gui/`, not yet written) is meant to
be a second client of the same small interface, so adding it adds files and
does not change the library. The interface has three parts.

**A run is a stream of results.** `series/prepare.stream_run(setup)` (over
`retrieval/run.py::iter_retrieval`) is a generator yielding one `SpectrumFits`
per spectrum as its fits finish — input order when serial, completion order
when parallel (`SpectrumFits.index` restores input order). A client stops a
run by no longer reading and closing the stream (`close()`, or `break` and
drop it): queued spectra are cancelled, fits already in a worker finish, and
the pool is shut down before `close()` returns. `collect_run(setup, items)`
turns the stream, or the items read before a stop, into a `ResultsTable`;
`series/run.py::run` is prepare → stream → collect → results folder. The CLI reads the stream in
its main loop; a GUI would read it in a worker thread that posts to the Tk
thread.

**Plotting is state → panels → layouts,** so the same panels can sit in one
command-line window or each in its own GUI window:

| Layer | Knows about | Lives in | Used by |
|---|---|---|---|
| **results and view** | the numbers (`SeriesResults`: latest fit per window, column time series, ratio regressions by ODR / Siegel / Theil-Sen over any window) and what is shown of them (`ViewState`, frozen: scroll, regression, colour, filter, selection) | `series/results.py`, `layouts/view_state.py` | every panel, CLI and GUI alike |
| **panels** | one `Axes` each: time series, ratio. `update(results, view)` redraws its own artists; the fit, the ratio and the scaled series are `FitPlot.update(fit)`, `RatioPlot.update(results, ...)` and `ScaledSeriesPlot.update(results, ...)`, drawn from library data | `layouts/canvas.py` (the panels), `plotting/fit.py`, `plotting/ratio.py`, `plotting/series.py` | any layout |
| **layouts** | where panels go, and the toolkit | CLI: `layouts/canvas.py` (one window of all panels, `pyplot`) and `layouts/inspector.py` (the same canvas, stepped through a finished series). GUI (not yet written): one Tk window or tab per panel, in `gui/` | the client only |

A panel never creates a figure or window, never calls `pyplot`, and never
draws itself to screen; the layout does. The regressions live in the results,
not in the panels, so both clients show the same slope. The time series
scales each column to its range, `(y − min) / (max − min)`; the `*PATH`
window gets no fit panel.

The CLI feeds `SeriesResults.add(item)` in its stream loop, always
(the final ratios go into `summary.txt` whether or not anything is drawn), and
redraws the canvas at most once per `--redraw-interval` (default 1 s) and at
the end: drawing costs far more than the state. A GUI would do
the same with a Tk timer, which can also redraw between results.
`AnalysisCanvas(results, view, interactive=...)` is a `pyplot` window only for
`--plot`; for `--save-plots` alone (headless) it is a bare
`matplotlib.figure.Figure`, so no GUI backend is loaded. Panels have a live
form (latest `scroll` regressed and highlighted) and a whole-series form
(`live=False`), which `canvas_figure` uses, for a live run's results or a
finished series' (`SeriesResults.from_table(ResultsTable.from_csv(...))`, which has
columns and ratios but no spectra, so no fit panels). The results read columns
through `ResultsTable.from_fits`, the same conversion as the CSV, so a run and
its reloaded table give identical slopes. A GUI would build one `SeriesResults`
and one `ViewState` per series, feed the results from its worker thread's items,
replace the view as its controls change, and give each panel its own
`Figure` in a Tk window.

Every run also writes `fits.npz` (`series/fits::write_fits`: per window, each
spectrum's measured, model and reference-continuum spectra on its measurement
grid and the fit's covariance, float64, in input order). `load_results(results_dir)`
reopens a folder — its `config.ini` rebuilt into config objects, its
`results_long.csv`, its fits — without refitting or building a reference, and
its results hold every fit: `ViewState.select(results, k)` returns a view
whose fit panels show the k-th spectrum's fits and whose ratio point is
highlighted, and the time series marks it with a red dashed line. The
inspector (`layouts/inspector.py`) is the canvas in its whole-series form plus
key and click bindings that replace the view and redraw; a GUI would bind its
own controls to the same `select`. The inspector needs `fits.npz`
(a folder written before 2026-11-12 fails with a `ResultsFolderError` saying
so); the composition analysis does not (`load_results(require_fits=False)`).

**Logging is configured by the client.** The library only creates loggers,
plus a `NullHandler` on `'plumeIR'`; importing it writes nothing anywhere. The
CLI attaches a console handler and a log file in the results folder (to the
`plumeIR`, `rfmwrapper` and `mieEODG` loggers, removed when the run ends); a
GUI would attach its log-console handler. A script calls `logging.basicConfig(level=logging.INFO)`.

Two more things that keep the library safe for a long-lived client such as a
GUI:
- a config built from data as well as from a file:
  `build_from_raw(raw, base_dir)`, which `build_from_config(path)` calls after
  `read_config`; `prepare_run` takes either a path or the built dict.
  `read_config` / `write_config` round-trip exactly (tested on both examples);
- default tables in `standards.py` that cannot be modified at run time, since a
  GUI process runs many analyses in one session and a change would leak from one
  to the next. They are `MappingProxyType` views and non-writeable arrays; an
  experiment script that needs another value rebinds the module attribute to
  `standards.freeze({...})`.
