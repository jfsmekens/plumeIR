# Using plumeIR

How to run plumeIR from the command line, what it writes, and how to analyse
the results. Installation and a first run are in the [README](../README.md);
writing a config is in the [config guide](CONFIG_GUIDE.md).

A *run* is one execution of plumeIR; the spectra it processes are a *series*;
what it writes is a *results folder*.

## Contents

- [The command line](#the-command-line)
  - [The inspector](#the-inspector)
  - [Names of quantities](#names-of-quantities)
  - [Plots of a finished series](#plots-of-a-finished-series)
- [Output](#output)
- [Errors and ratios](#errors-and-ratios)
- [Composition analysis](#composition-analysis)
- [Solar occultation](#solar-occultation)

## The command line

```
plumeIR CONFIG [--parallel [--workers N]] [--output-dir DIR] [--recompute]
               [--plot] [--save-plots] [--redraw-interval SECONDS] [--inspect]
               [--analyse [--view]] [--preprocess-only]
               [--color-by NAME] [inspector options]
plumeIR RESULTS_FOLDER [--analyse [--view]] [--inspect [inspector options]] [--color-by NAME]
plumeIR analyse RESULTS_FOLDER [RESULTS_FOLDER ...] [options]
plumeIR plot RESULTS_FOLDER {list,ratio,series,canvas} [options]
plumeIR sun CONFIG [--csv FILE]
plumeIR sounding --lat LAT --lon LON --time TIME [options]
```

`python -m plumeIR` is the same program. `plumeIR analyse` analyses finished
series ([Composition analysis](#composition-analysis)); `plumeIR sun` checks a
solar config before fitting ([Solar occultation](#solar-occultation));
`plumeIR sounding` downloads the radiosonde sounding nearest a site and time
(UTC), and with `--climatology ATM` also writes the profile merged with it.
Each has `--help`. The options of a run, for every geometry:

| Option | Effect |
|---|---|
| `--parallel` | fit spectra in a process pool (not with `update_params`) |
| `--workers N` | pool size (default: one per CPU) |
| `--output-dir DIR` | parent of the results folder (default `./plumeIR_results`) |
| `--recompute` | rebuild the references instead of loading them from the cache |
| `--plot` | live window: fits, column time series, gas ratios |
| `--save-plots` | write the canvas and final figures, and the preprocessing figures, to the results folder; without `--plot`, no window opens. `plumeIR plot RESULTS_FOLDER canvas` writes them for a finished series. With `--preprocess-only`, only the preprocessing figures |
| `--redraw-interval SECONDS` | redraw (and save a frame) at most this often, default 1 s; 0 redraws after every spectrum |
| `--color-by NAME` | colour of the points on the gas-ratio plots ([names](#names-of-quantities)), e.g. `--color-by N2O`, or `species` (the y species' own colour) or `none`. Overrides `*PLOT color_by`; works with `--plot`, `--save-plots`, `--inspect` and `--analyse` |
| `--inspect` | step through the fits of a series in a window ([The inspector](#the-inspector)); a config is run first |
| `--analyse` | when the run is done, write its composition analysis to `RESULTS_FOLDER/analysis/` with the default settings ([Composition analysis](#composition-analysis)); on a results folder, analyse it. With `--inspect`, the analysis comes first. A run stopped with Ctrl-C is not analysed |
| `--preprocess-only` | load and preprocess the spectra, build the references, measure the whole-spectrum background and registration (solar: the sun fraction), write `preprocess.csv` and the summary, and fit nothing |

The config is checked completely before anything runs: a mistake stops the
run with a message naming the key, before a results folder is created. Ctrl-C
stops a run and keeps the spectra already fitted.

### The inspector

`plumeIR RESULTS_FOLDER --inspect` shows a finished series one spectrum at a
time: its fits, and where it lies in the time series and on the ratio plots.

| Key | Effect |
|---|---|
| ←/→, PgUp/PgDn, Home/End | step by 1 or 10 spectra, or to the first or last |
| click | on the time series or a ratio plot: that spectrum |
| `c` / `C` | next / previous colour of the ratio points |
| `f` | the filter (`--where`, `--from`, `--to`) off and on |
| `r` | next regression: Siegel, Theil-Sen, York (ODR) |
| `i` | print the spectrum's results to the terminal |

These options choose what it shows; they also work with `--plot`, whose window
becomes the inspector when the run ends.

| Option | Effect |
|---|---|
| `--ratios Y:X ...` | ratio plots, of any two [quantities](#names-of-quantities), instead of the config's |
| `--series NAME ...` | quantities of the time series, instead of the targets |
| `--regression {york,siegel,theil}` | line of the ratio plots, instead of the config's |
| `--where COND`, `--from TIME`, `--to TIME` | a filter, as in [`plumeIR plot`](#plots-of-a-finished-series): other spectra are drawn faint, left out of the lines and stepped over |

```bash
plumeIR RESULTS_FOLDER --inspect --ratios HCl:SO2 --series SO2 FIT0_shift --where "FIT0_R2>0.9"
```

### Names of quantities

Where an option takes a name, it is anything with one value per spectrum:

| Name | Meaning |
|---|---|
| `SO2`, `plume_temp` | a target: its column, or the parameter's value |
| `FIT1_SO2`, `FIT3_atm_temp`, `PATH_CH4` | any parameter of a window, target or not |
| `FIT1_R2`, `FIT1_rmse` | a window's fit quality |
| `SO2.err` | the 1σ fit error |
| `XN2O`, `dXN2O` | solar: Xgas, and ΔX once the series is analysed |
| `time` | time |
| `sun_fraction` (or `visible`), `sun_elev`, `airmass` | solar |
| `tracer` | layer: the path length from the `*PATH` window (finished series); solar: XN2O |
| `plume` | the SO2 column, else the first target's |
| `reg_lag_mid`, `env_bt_opaque`, ... | a column of `preprocess.csv` starting `bkg_`, `reg_` or `env_` |

Upper or lower case does not matter. A parameter that is not a target needs
its window (`FIT1_fov`) unless only one window has it or fits it. A name that
is unknown or could mean several is refused with a list of those there are.

### Plots of a finished series

`plumeIR plot` draws any [quantities](#names-of-quantities) of a results folder,
without fitting anything again, into `RESULTS_FOLDER/plots/`:

```bash
plumeIR plot RESULTS_FOLDER list
plumeIR plot RESULTS_FOLDER ratio HCl:SO2 --color-by FIT0_R2
plumeIR plot RESULTS_FOLDER ratio FIT1_fov:FIT1_shift
plumeIR plot RESULTS_FOLDER series SO2 plume_temp fov --where "FIT0_R2>0.9"
plumeIR plot RESULTS_FOLDER canvas
```

`list` prints the names and the range of each; `ratio` draws one scatter plot per
pair `Y:X`; `series` stacks panels against time, one per name (without names: the
targets, R² and, for solar, the sun fraction), a name that several windows have in
one panel; `canvas` writes the figures of `--save-plots`.

| Option | Effect | For |
|---|---|---|
| `--color-by NAME` | colour the points | all but `list` |
| `--output-dir DIR` | where to write | all but `list` |
| `--regression {york,siegel,theil,none}` | the line; `ratio`: York between two species, otherwise none; `canvas`: that of the config | `ratio`, `canvas` |
| `--where COND` | only spectra that meet a condition, `NAME<VALUE` with `<`, `<=`, `>` or `>=`, in quotes; repeat it to require several | all but `list` |
| `--from TIME`, `--to TIME` | a time range on the instrument clock, `HH:MM` or `YYYY-MM-DDTHH:MM` | all but `list` |
| `--errors`, `--no-errors` | 1σ fit errors (default: on `series` only) | `ratio`, `series` |
| `--color-range LO HI` | ends of the colour scale (default: the 2nd-98th percentiles) | `ratio`, `series` |
| `--show` | also open a window | `ratio`, `series` |
| `--format {png,pdf,svg}`, `--csv` | figure format; also write the points | `ratio`, `series` |
| `--overlay`, `--utc` | one panel (same units); UTC time axis | `series` |

The line is a quick look. The ratios to quote, with their backgrounds and
errors, come from [`plumeIR analyse`](#composition-analysis).

## Output

Each run writes one results folder, `<output-dir>/<config name>_<YYYYmmdd-HHMMSS>/`:

| File | Content |
|---|---|
| `config.ini` | the config as run, every path resolved to absolute |
| `results_long.csv` | every parameter of every fit, with its error, one row per spectrum × window × parameter |
| `results_wide.csv` | the target columns, one row per spectrum (gases in molec cm⁻², aerosols in g m⁻²) |
| `summary.txt` | package versions and git commits, spectra loaded and fitted, the ILS, convergence and R² per window, the final gas ratios, the whole-spectrum preprocessing's series-level results |
| `fits.npz` | every fit's measured and model spectra and its covariance, for `--inspect` and the composition analysis |
| `preprocess.csv` | per spectrum, measured before the fits: the background and wavenumber registration, the envelope peak, the relative scale (layer) and the opaque-band air temperature (emission); solar: the sun fraction instead, skipped spectra included (`*PREPROCESS`; otherwise not written when both products are off) |
| `run.log` | the full log, including RFM and Mie progress |
| `analysis/` | with `--analyse`: the composition analysis ([Composition analysis](#composition-analysis)) |
| `preprocess.npz` | the spectra as fitted, their hulls, the background in the opaque bands and the registration's sub-band lags, for the preprocessing plots (tens of MB for a few hundred spectra) |
| `plots/` | with `--save-plots`: the final canvas, fits, time series and ratio figures, and canvas frames; `preprocess_*.png`: spectra with hulls and bands, registration, background (layer), relative scale (layer), time series and scatter against the fitted targets |

## Errors and ratios

**Reported errors are fit errors only.** A column's error comes from the fit covariance, so it assumes the forward model is exact and the residual is white noise. It contains nothing from fixed parameters (temperatures, path length, atmosphere profile), line-list intensities or calibration, and spectrally structured residuals make it too small. Treat it as a lower bound. On the layer validation data, the HCl/SO2 points scatter about 5 times more than their errors predict (MSWD 25).

A gas ratio regression (`*PLOT regression`) is Siegel (default), Theil-Sen, or `odr`. `odr` is weighted orthogonal-distance regression solved by York et al. (2004), *Am. J. Phys.* **72**, 367, weighted by both columns' fit errors. Its quoted error is scaled up by √MSWD when the points scatter more than those errors allow; the MSWD is in `summary.txt`.

## Composition analysis

The analysis reads a results folder and refits nothing. It quotes the
ratio of every target against a reference gas, the plume's molar fractions
(gases) and mass fractions (gases and aerosols), and how they change through
the series.

```
plumeIR analyse RESULTS_FOLDER [RESULTS_FOLDER ...] [--output-dir DIR] [--width W]
                [--spectra] [--reference GAS] [--gases GAS ...]
                [--exclude SPECIES ...] [--min-r2 R2]
                [--no-jackknife] [--independent-errors] [--no-plots] [--view]
                [--min-visible F] [--plume-sigma K] [--background-degree D]
                [--xgas-color-by NAME]
                [--ratio-color-by NAME]
```

`plumeIR CONFIG --analyse` (or `plumeIR RESULTS_FOLDER --analyse`) runs the same
analysis with the defaults below and writes the same files.

| Option | Effect |
|---|---|
| `--output-dir DIR` | where to write; default `RESULTS_FOLDER/analysis/` for one folder, required for several |
| `--width W` | window width in minutes (default 2): the moving ratios and composition, and the pooled ratio's per-window backgrounds |
| `--spectra` | `--width` counts spectra instead of minutes |
| `--reference GAS` | gas the ratios are quoted against (default SO2, else the first target) |
| `--gases GAS ...` | species to analyse (default every target of the series; solar: but N2O fitted as an ambient gas, which measures the light path and not the plume) |
| `--exclude SPECIES ...` | species to leave out, e.g. an aerosol that is fitted but is not part of the plume. Never decided from the data: a species that falls as the reference gas rises can still be an emission |
| `--min-r2 R2` | leave out spectra whose window fitted below this R² |
| `--no-jackknife` | skip the jackknife errors (faster) |
| `--independent-errors` | ignore the error correlation of species fitted in the same window |
| `--no-plots` | write the tables only |
| `--view` | open the overview page in a window: ←/→ step through the windows spectrum by spectrum, PgUp/PgDn by a window width, Home/End go to the ends, a click on a time panel selects that time, `w` returns to the whole series. One results folder; also `plumeIR RESULTS_FOLDER --analyse --view` |
| `--min-visible F` | solar: the least sun fraction of the spectra used for full-sun ratios and Xgas (default 0.9) |
| `--plume-sigma K` | solar ΔX: a spectrum is out of the plume where the reference gas is below K times its fit error (default 3) |
| `--background-degree D` | solar ΔX: degree of the background polynomial in time |
| `--xgas-color-by NAME` | solar Xgas figures: what colours the points: `gas` (default), `window` or a [name](#names-of-quantities) |
| `--ratio-color-by NAME` | gas-ratio scatter figures: what colours the points, as `--color-by` of a run (default the run's `*PLOT color_by`) |

Several results folders are analysed each on its own, then compared side by side.
Their series may cover the same spectra, for example one dataset under two configs.

| File | Content |
|---|---|
| `analysis.txt` | settings and versions; per series, each ratio three ways (the series' regression line, the pooled ratio and the all-species fit), the 5-95% range of the window ratios, the molar and mass fractions, and the number of independent sources the data supports. Also printed |
| `ratios.csv` | per series and species: those numbers with their errors and MSWD |
| `moving_composition.csv` | per spectrum: the ratios and fractions of its window, with errors |
| `xgas.csv`, `xgas_timeseries.png` | solar (experimental): Xgas of each ambient gas, per spectrum |
| `rank.csv` | per series and number of sources: χ², degrees of freedom, and what noise alone would give |
| `overview.png` | one page per series: the ratios to quote, each ratio against time and against the reference gas, and the composition |
| `diagnostics/` | figures of whether the model holds: the source count, and each window's scatter and range of plume |
| `composition*.png`, `analysis_ratio_*.png`, `analysis_window_*.png` | the fractions (donut and stacked against time), and each ratio's regression and moving windows; with several series, `composition_series.png` and `ratios_series.png` compare them |

How to read it:

- **Quote the pooled ratio.** It fits one slope through the whole series with a
  separate background in each window. The single regression line through the
  series is biased when the background drifts with the plume (2-5% high on the
  layer validation series).
- **Errors are block-jackknife errors** (one block per window), which include
  slow variation along the series. They are 1.4-1.9 times York's errors on the
  layer validation series.
- **Species fitted in the same window have correlated errors.** Results folders written
  since 3.0.0rc5 store each fit's covariance, and the analysis uses it in the
  regressions and the all-species fit. Older folders, and folders without
  `fits.npz`, are analysed with independent errors and a warning.
- **Aerosols are by mass.** An acid aerosol is counted as its acid content.
  Ratios involving an aerosol are in g g⁻¹, and molar fractions cover the
  gases only.
- **More than one source.** The rank table reports how much a second source
  improves the fit beyond what noise would give. A large excess means the
  plume is not one fixed mixture, or the errors understate the scatter. The
  single-source fractions then average over the mixtures.
- **The errors are still fit errors** (see [Errors and ratios](#errors-and-ratios)). A
  species held at a fit bound, such as an aerosol at zero in most spectra,
  has a linearised two-sided error, and its ratio is fragile.

## Solar occultation

A solar run uses the same `plumeIR CONFIG` command as the other geometries;
`type : solar` in the config selects it. Plume columns and ratios in
mid-infrared windows are supported; the rest is experimental ([What v3.0
supports](../README.md#what-v30-supports)).

**1. Install the solar atlas**, once ([The solar line
spectrum](../README.md#the-solar-line-spectrum)).

**2. Write the config.** Copy `examples/solar.ini` and set:

| Key | Value |
|---|---|
| `*DATA data_dir` | the folder of spectra |
| `*DATA utc_offset` | hours the acquisition computer's clock was ahead of UTC, whatever the site's own time zone (1 for a laptop on UK summer time; 0 for Bruker files, which record UTC). The sun's position depends on it |
| `*GEOMETRY lat`, `lon` | the observing site, degrees north and east (west is negative) |
| `*GEOMETRY obs_height` | the observer's altitude, km |
| `*GEOMETRY atm_path` | an RFM profile for the latitude and season (`sas.atm` is subarctic summer, `mls.atm` mid-latitude summer, `tro.atm` tropical) |
| `*GEOMETRY plume_height` | altitude of the middle of the plume where the sun's light crosses it, km. 1 km too high changes SO2 by about −2% and HCl by about +1% |
| `*GEOMETRY tracking` | `manual` for a hand-aimed instrument or mirror; `active` (a sun tracker) is experimental |

The other keys can stay as they are. [Section 3.3 of the
guide](CONFIG_GUIDE.md) explains them.

**3. Check it before fitting:**

```bash
plumeIR sun examples/solar.ini
```

This takes seconds and fits nothing. It prints the time of the first and last
spectrum in UTC, the sun's elevation and azimuth at each, how much of the sun
the spectra saw, and how many would be skipped. **Compare the UTC times and
the azimuth with your field notes:** a wrong clock or site shifts every
column, and the fits can look just as good. `--csv FILE` writes the same
for every spectrum.

**4. Run it:**

```bash
plumeIR examples/solar.ini --parallel --save-plots
```

Then analyse the composition, with the name of the results folder the run
printed. The example fits ambient N2O as a check; the composition leaves it out:

```bash
plumeIR analyse plumeIR_results/solar_20261207-101500
```

**5. Read the results.**

- Columns are **slant columns**, along the line to the sun.
- **Columns read low when part of the sun is out of view** (hand tracking,
  cloud). Those spectra have `sun_partial` set in `results_wide.csv`: take absolute columns
  from the others. Spectra that saw less than a fifth of the sun are not
  fitted (`min_sun_fraction`). `preprocess.csv` lists every spectrum.
- **Ratios** are given twice in `summary.txt` and the analysis, from all
  spectra and from full-sun spectra alone. If the two differ by more than
  their errors, quote the full-sun one.
- Xgas and its excess over the background (`xgas.csv`) are experimental.

The profile can also be adjusted to the day's weather balloon with `*GEOMETRY
sounding : auto`, which downloads the nearest sounding. To look at that
sounding first:

```bash
plumeIR sounding --lat 63.86 --lon -22.32 --time 2021-08-12T14:00
```
