# plumeIR

> **Pre-release (3.0.0rc9).** This is a preview of plumeIR v3 on the
> `v3-preview` branch, published so it can be tried before release. Results
> and config keys may still change. The stable version is v2.0, on `main`
> and at tag `v2.0`.

plumeIR retrieves gas and aerosol column amounts from open-path Fourier
transform infrared (OP-FTIR) spectra, with volcanic plumes as its main
application. It fits a physical forward model to each measured spectrum:
line-by-line gas optical depths from the Reference Forward Model (RFM),
aerosol optical properties from Mie theory, and the instrument line shape
(ILS) of the spectrometer. The output is a column per species per spectrum,
with gas ratios from regression across spectra.

Version 3 is a ground-up rewrite of plumeIR v2. It separates the forward
models from the fitting engine, so geometries are interchangeable and spectra
can be fitted in parallel. It also corrects several physics faults in v2 that
changed retrieved columns ([CHANGELOG.md](CHANGELOG.md)).

## Contents

- [What v3.0 supports](#what-v30-supports)
- [Installation](#installation)
- [Quick start](#quick-start)
- [Documentation](#documentation)
- [Validation](#validation)
- [Citing](#citing)
- [Licence](#licence)
- [Development](#development)

## What v3.0 supports

**Measurement geometries**

| Geometry | Measurement | Forward model |
|---|---|---|
| `layer` | a plume in front of a hot source (lava, a lamp), single-beam spectra, mid-infrared windows | source × plume transmittance × ambient transmittance × polynomial, optional plume gas self-emission |
| `emission` | an upward-looking spectrometer viewing a plume against cold sky, absolute calibrated radiance (thermal infrared) | two atmospheric layers (below and above the plume) from one RFM run per water-vapour scaling, plume gases and aerosols in between |
| `solar` | a spectrometer following the sun through a plume, single-beam spectra, mid-infrared windows | solar continuum (polynomial) × solar line spectrum × ambient transmittance along the ray-traced slant path at the sun's elevation for each spectrum × plume transmittance |

**Supported**
- NLLS retrieval (`scipy.optimize`), fitting spectra one after another or in parallel.
- MIDAC (`.spc`) and Bruker OPUS instruments. ILS settings (maximum OPD, apodisation) are read from the files.
- Solar occultation: plume gas columns and ratios in mid-infrared windows. Checked on one day, one eruption and one hand-tracked MIDAC. Columns read low when part of the sun is out of view, for a reason not yet known, so those spectra are marked and each ratio is also given from full-sun spectra alone; very thin plumes have an error floor ([config guide](docs/CONFIG_GUIDE.md), section 3.3). Needs the ACE-FTS solar atlas, which you download yourself (see [The solar line spectrum](#the-solar-line-spectrum)).
- Plume aerosols with Mie optical properties in the emission geometry: sulphuric acid, volcanic ash and the other entries of mieEODG's refractive-index database.
- A command-line program with a live display of the fits, the column time series and the gas-ratio regressions. A finished series can be reopened in an inspector.
- A composition analysis of finished series: gas ratios, molar and mass fractions, and how they change through the series.

**Shipped but experimental** (each logs a warning at run time)
- Solar occultation beyond plume columns and ratios: Xgas and its excess over a background (ΔX), untested on spectra outside a plume and with XN2O differing by 15% between windows; near-infrared windows; active sun trackers; Bruker spectra.
- Optimal estimation (`retrieval_method : oe`): works, but how to specify priors is still open.
- In the layer geometry, HF and plume aerosols (the example's 4020-4060 and 750-1250 cm⁻¹ windows): no v3 validation. HF reads 2.9 times v2's on the one dataset compared, plausibly for the line-shape reason that HCl does, which a comparison with v2 cannot confirm; a fitted WATER radius sits on its lower bound in most spectra.
- A gas fitted in both the ambient air and the plume (`{GAS}_atm` + `{GAS}`; layer and solar), and a plume temperature passed from one fit window to the next (`plume_temp_from`; layer).

**Not in v3.0**
- Fitting the difference between plume and clear-sky radiance (`fit_difference`): refused at config time.
- A layer retrieval against a no-plume reference spectrum (`no_gas`): refused at config time.
- A graphical interface.
- SiF4, for which no adequate high-resolution cross-section is available.

## Installation

### Requirements

- **Python 3.11 or later.** A fresh conda or virtual environment is recommended.
- **A Fortran compiler** for mieEODG's Mie kernel: `brew install gcc` (macOS), `sudo apt install gfortran` (Debian/Ubuntu), or `conda install -c conda-forge gfortran`. Without one, mieEODG falls back to a much slower pure-Python kernel.
- **git**, to install the companion packages from GitHub.
- **RFM** and a **HITRAN** line list, which you obtain yourself (see [Setting up RFM](#setting-up-rfm)).

### Steps

Create and activate an environment, for example with conda:

```bash
conda create -n plumeir -c conda-forge python=3.12 gfortran
```

```bash
conda activate plumeir
```

Install the two companion packages, which are not on PyPI, from GitHub:

```bash
pip install "git+https://github.com/jfsmekens/RFMwrapper.git"
```

```bash
pip install "mieEODG[lut] @ git+https://github.com/jfsmekens/mieEODG.git"
```

The `[lut]` extra (xarray, netCDF4) is required: without it mieEODG cannot
save its aerosol tables, and rebuilds them on every run.

Then install plumeIR, with the Bruker reader (leave out `[bruker]` if you only
use MIDAC files):

```bash
pip install "plumeIR[bruker] @ git+https://github.com/jfsmekens/plumeIR.git@v3-preview"
```

That does not include the `examples/` folder and the documentation. To get
them, clone the preview branch:

```bash
git clone -b v3-preview https://github.com/jfsmekens/plumeIR.git plumeIR-v3
```

To work on the code, install the clone in editable mode instead:
`pip install -e ".[bruker,test]"` from inside it.

### Updating the companion packages

plumeIR asks only for a minimum version of rfmwrapper and mieEODG, so fixes
to either reach you without a new plumeIR. To update, rerun the same command
with `--upgrade`, e.g.
`pip install --upgrade "git+https://github.com/jfsmekens/RFMwrapper.git"`.
To update the plumeIR preview itself, add `--force-reinstall --no-deps` to its
command, since pip skips a version it already has.
Every run records the installed versions and their git commits in its
`summary.txt` ([Output](docs/USAGE.md#output)), so a result can always be traced to the
code that made it.

### Setting up RFM

**RFM is not distributed with plumeIR, and must not be redistributed.** It is
written and maintained by Anu Dudhia (University of Oxford), who supplies it
on request: see the [RFM home page](https://eodg.atm.ox.ac.uk/RFM/) and follow
the [RFM installation guide](https://eodg.atm.ox.ac.uk/RFM/sum/rfm_installation.html).
RFM also needs a HITRAN line list, which you obtain from
[hitran.org](https://hitran.org) under HITRAN's terms and convert to RFM's
binary format with RFM's own tools.

rfmwrapper expects the standard RFM tree:

```
<rfm_dir>/
    source/rfm          the compiled executable
    atm/                atmosphere profiles (e.g. mls.atm)
    Hitran/hitran*.bin  the binary line list
```

Point rfmwrapper at it once; the setting is stored in
`~/.config/rfmwrapper/config.ini` and shared by every environment:

```bash
python -m rfmwrapper configure
```

Or set the environment variable `RFM_DIR` (and `HITRAN_PATH` if the line list
is elsewhere). `python -m rfmwrapper show` prints what rfmwrapper will use.
`plumeIR` checks this before every run. If anything is missing it stops, before
creating a results folder, and prints what it looked for and these steps.

If you use plumeIR, please cite RFM: Dudhia, A. (2017), The Reference Forward
Model (RFM), *J. Quant. Spectrosc. Radiat. Transfer* **186**, 243-253.

### The solar line spectrum

The solar geometry models the sun's own absorption lines with the ACE-FTS
atlas of the infrared solar spectrum, which is not distributed with plumeIR.
Download `ace-solar-spectrum.txt` from <https://databace.scisat.ca/solarspectrum/>
and save it as `~/.plumeIR/data/solar/ace-solar-spectrum.txt`. A solar run
without it stops with these instructions, before creating a results folder. Each run's `summary.txt` records
the file, its checksum and its citation: Hase, F., Wallace, L., McLeod,
S. D., Harrison, J. J. and Bernath, P. F. (2010), The ACE-FTS atlas of the
infrared solar spectrum, *J. Quant. Spectrosc. Radiat. Transfer* **111**,
521-528.

## Quick start

The `examples/` folder holds one config per geometry:

| Config | Measurement | Retrieves |
|---|---|---|
| `layer.ini` | MIDAC, a plume in front of lava | SO2, HCl, CO, CO2, H2O, HF and aerosol, in five fit windows, and a check of the path length |
| `emission.ini` | Bruker, a plume against the sky | SO2, sulphate and ash |
| `solar.ini` | MIDAC, the sun through a plume | SO2 and HCl, and ambient N2O as a check |

The spectra are not in this repository. From its root,

```bash
plumeIR example-data layer        # or emission, solar, all
```

downloads an example's spectra, checks them and unpacks them into `data/`,
where the configs look for them. They are licensed CC BY 4.0
([jfsmekens/plumeIR-example-data](https://github.com/jfsmekens/plumeIR-example-data)).
The notebooks in [examples/notebooks/](examples/notebooks/) walk through each
example: the command line, the same run from Python, the composition
analysis, the emission and the solar geometry.
<!-- Developer: add the example data's DOI here once Zenodo archives the data repository. -->

Copy the config closest to your measurement, set `data_dir` to the folder
holding your spectra and the `*GEOMETRY` values to your setup ([config
guide](docs/CONFIG_GUIDE.md)), then:

```bash
plumeIR examples/layer.ini --plot
```

The first run builds the references (RFM and Mie calculations), which takes
minutes to tens of minutes; they are cached in `~/.plumeIR/cache/` and later
runs load them in seconds. The `--plot` window shows each fit, the target
columns and the gas ratios as spectra are fitted, and turns into the inspector
when the run ends. Results go to `plumeIR_results/layer_<date>-<time>/`.

| To | Use |
|---|---|
| fit in parallel and save figures, with no window | `plumeIR CONFIG --parallel --save-plots` |
| step through the fits of a results folder | `plumeIR RESULTS_FOLDER --inspect` |
| analyse the plume composition | `plumeIR analyse RESULTS_FOLDER` |
| plot any retrieved quantity | `plumeIR plot RESULTS_FOLDER ratio HCl:SO2` |
| check a solar config before fitting | `plumeIR sun CONFIG` |

The same run from Python:

```python
import plumeIR

if __name__ == "__main__":
    results = plumeIR.run("examples/layer.ini")  # writes the results folder; save=False keeps it in memory
    print(results.table.wide())
```

Reopening a results folder, the plot functions and the analysis from a
script or a notebook: [From Python](docs/USAGE.md#from-python).

## Documentation

| Document | For |
|---|---|
| [docs/USAGE.md](docs/USAGE.md) | the command line, the output files, the composition analysis, Python, a solar walkthrough |
| [examples/notebooks/](examples/notebooks/) | five notebooks, run with their outputs: a run from the command line and from Python, the composition analysis, emission, solar |
| [docs/CONFIG_GUIDE.md](docs/CONFIG_GUIDE.md) | how to write a config: what to measure, how to choose windows, worked examples, common mistakes |
| [docs/CONFIG_REFERENCE.md](docs/CONFIG_REFERENCE.md) | every config key |
| [CHANGELOG.md](CHANGELOG.md) | moving from v2, and what changed in each preview |
| [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md) | the code map, for contributors |

Two things to know before reading results:

- **Reported errors are fit errors only**, a lower bound: they leave out fixed
  parameters, line intensities and calibration ([Errors and
  ratios](docs/USAGE.md#errors-and-ratios)).
- **Coming from v2, `polydeg` is now the polynomial's degree**, not its number
  of coefficients: write v2's `polydeg : 3` as `polydeg : 2`.

## Validation

v3.0 has been checked on real datasets against earlier codes' fits of the same spectra.

| Geometry | Data | Reference | Result |
|---|---|---|---|
| layer, single beam | 418 MIDAC spectra against a lava source, 2021-08-11, windows SO2 / HCl / CO+CO2 | plumeIR v2 rerun with matched settings | SO2 v3/v2 1.007 (R 0.997). HCl (1.90), CO (1.69) and CO2 (1.47) differ, in part by v2's known ILS faults (CHANGELOG) |
| emission, absolute radiance | 300 Bruker spectra, Stromboli, 2019-09-11, 750-1250 cm⁻¹, SO2 + ash + H2SO4 | the earlier emission code's fits of the same spectra | SO2 r = 0.97, v3/earlier 0.83; ash events agree in timing (r 0.85) |
| solar | 556 hand-tracked MIDAC spectra, Geldingadalir (Fagradalsfjall), 2021-08-12, windows SO2 / HCl / N2O | an earlier solar code's fits of the same spectra | SO2 r = 0.99, v3/earlier 0.91 (1.01 without the solar line spectrum, which v3 adds); HCl/SO2 per spectrum, median 0.041 against 0.040. By ODR, HCl/SO2 0.0280 ± 0.0016 on this series and 0.0286 ± 0.0026 on a second of the same day (0.0279 and 0.0304 from full-sun spectra) |

All spectra converge in the layer and emission datasets; in the solar one,
the 37 spectra with less than a fifth of the sun in view are skipped and
every other converges. The reasons for each difference from
v2 are given in the [CHANGELOG](CHANGELOG.md).

**What this shows, and what it does not.** The earlier codes are references,
not truth: agreement in time (r 0.97-0.99) shows v3 follows the same plume,
and each difference in level comes from a change in the model, not from a
measurement of the true column. The absolute columns rest on the forward
model itself, whose parts are each checked against direct RFM runs (the gas
tables, the H2O continuum, the emission layering) and which recovers known
columns from synthetic spectra (the test suite). Against v2, the HCl, CO and
CO2 factors are larger than v2's known line-shape faults explain on their
own; v3's line shape is the better-founded of the two, but the remainder is
not explained. HF and aerosols in the layer geometry have no v3 validation
and are experimental ([What v3.0 supports](#what-v30-supports)).

## Citing

If you use plumeIR in published work, please cite:

- plumeIR v3: the Zenodo record of the release (DOI to be added at release).
- The method papers:
  - Smekens, J.-F., Mather, T. A., Burton, M. R., La Spina, A., Kabbabe, K.,
    Esse, B., Varnam, M., & Grainger, R. G. (2023). Quantification of gas,
    ash, and sulphate aerosols in volcanic plumes from open path Fourier
    transform infrared (OP-FTIR) emission measurements at Stromboli volcano,
    Italy. *Frontiers in Earth Science*, 10, 1005738.
    [doi:10.3389/feart.2022.1005738](https://doi.org/10.3389/feart.2022.1005738)
    (emission geometry).
  - Smekens, J.-F., Mather, T. A., Burton, M. R., Varnam, M., & Pfeffer, M. A.
    (2024). Rapid primary sulfate aerosol generation observed with OP-FTIR in
    the eruptive plume of the Fagradalsfjall basaltic eruption, Iceland, 2021.
    *Journal of Geophysical Research: Atmospheres*, 129(12), e2023JD040574.
    [doi:10.1029/2023JD040574](https://doi.org/10.1029/2023JD040574)
    (layer geometry).
- FTIR_FIT, the original IDL code on which plumeIR is based: Burton, M. R.,
  Allard, P., Muré, F., & La Spina, A. (2007). Magmatic gas composition reveals
  the source depth of slug-driven Strombolian explosive activity. *Science*,
  317(5835), 227-230.
  [doi:10.1126/science.1141900](https://doi.org/10.1126/science.1141900)
- RFM: Dudhia, A. (2017), *J. Quant. Spectrosc. Radiat. Transfer* **186**, 243-253.
- HITRAN, in the edition your line list comes from (see [hitran.org](https://hitran.org)).
- The refractive-index sources of the aerosols you fit, as listed by mieEODG.
- The example spectra, if you use them: the paper named in each dataset's `README.txt`.

## Licence

MIT; see [LICENSE](LICENSE). RFM and HITRAN are not part of plumeIR and are
covered by their own terms. The optional Bruker reader, `brukeropusreader`,
is GPLv3. plumeIR only imports it, and neither includes nor redistributes it.

## Development

```bash
pip install -e ".[bruker,test]"
```

```bash
python -m pytest test -q
```

Tests that need RFM or the local validation datasets skip when they are
absent. After changing a config key in `plumeIR/config/keys.py`, regenerate
the reference (a test fails while it is stale):

```bash
python -m plumeIR.config.keydoc docs/CONFIG_REFERENCE.md
```

The code map is [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md).
