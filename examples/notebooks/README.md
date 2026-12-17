# Example notebooks

Each notebook runs one of the example configs in `examples/` on measured
spectra and is saved with its outputs, so it can be read here without
running it.

| Notebook | Shows | Needs RFM |
|---|---|---|
| [01_command_line](01_command_line.ipynb) | the layer example run with the `plumeIR` command, and what its results folder holds | yes |
| [02_python](02_python.ipynb) | the same retrieval from Python, step by step: the config, the reference tables built with RFM, one fit, the whole series | yes |
| [03_composition](03_composition.ipynb) | a finished series: gas ratios, whether they change, how many sources, the plume's composition | no (reads notebook 1's results) |
| [04_emission](04_emission.ipynb) | a plume against the sky: calibrated radiance, a layered atmosphere, sulphate and ash | yes |
| [05_solar](05_solar.ipynb) | the sun through a plume: checking clock and site, partial sun, full-sun ratios | yes, and the solar atlas |

To run them yourself:

1. Install plumeIR and RFM (README, "Installation"), and Jupyter in the same
   environment, e.g. `conda install -c conda-forge jupyterlab`.
2. Clone the repository and open this folder: `jupyter lab examples/notebooks`.
3. Run a notebook from the top. Each downloads the spectra it needs the first
   time (`plumeIR example-data`, CC BY 4.0) into `data/` at the root of the
   clone.

The first run of each example builds its reference tables with RFM, which
takes minutes; they are cached in `~/.plumeIR/cache/`. Notebook 2 keeps its
own cache in `cache/` here, to show the build: delete it afterwards.
