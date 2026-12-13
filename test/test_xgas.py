"""
Tests for Xgas and ΔX of solar runs (``plumeIR.analysis.xgas``) and their figures.

Validated first (2026-12-02) on a synthetic run with a known answer: a
linear XCO2 background in time (410 ppm, +3 ppm/h), plume CO2 = 5 × SO2
(slant), out-of-plume stretches at both ends, a fifth of the spectra with the
sun partly covered and every column 2% low there.  The background is
recovered to 0.009 ppm (noise 0.05 per spectrum), ΔSCD/SO2 by York on the
excess and the pooled ratio (which needs no background) both to 5 within
their errors — once the dimmed spectra are masked from the total column;
unmasked, the 2% loss gives 861 and 11 434.  The pooled ratio also needs
the ambient column's airmass term removed (``apply_xgas``): 45 ± 40 before,
5.10 ± 0.97 after (5.06 ± 0.71 on a run with no out-of-plume spectra);
York on the excess 5.02 ± 0.10, MSWD 0.95.  On the two
real solar sets (2021-08-12) no spectrum is out of plume (SO2 ≥ 3.4σ), so
there is no background and the run falls back to the pooled ratio.

Run with:  pytest test/test_xgas.py -v
"""

from __future__ import annotations

from datetime import datetime, timedelta, timezone
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from plumeIR.analysis.data import composition_table
from plumeIR.analysis.ratios import pooled_ratio, series_ratios
from plumeIR.analysis.xgas import (
    COL_TIME_UTC, COL_VISIBLE, MIN_BACKGROUND_POINTS, XgasSettings, apply_xgas,
    xgas_summary, xgas_table,
)
from plumeIR.config.objects import FitWindowConfig, PlotConfig, SolarGeometry
from plumeIR.exceptions import PlumeIRError
from plumeIR.quantities import QuantityTable
from plumeIR.retrieval.results import ResultsTable

WINDOWS = [FitWindowConfig(label="FIT0", wn_start=2450.0, wn_stop=2550.0,
                           atm_gases=("CO2", "H2O"), plume_gases=("SO2",), plume_aero=(),
                           targets=("SO2", "CO2"), polydeg=2)]
CONFIG = {"geometry": object(), "windows": WINDOWS, "plot": PlotConfig()}
T0 = datetime(2021, 8, 12, 14, 0, 0)
N, STEP = 300, 10.0             # spectra, seconds
CLEAR = 60                      # out of plume: the first and last CLEAR spectra
BG0, BG_SLOPE = 410.0, 3.0      # XCO2 background [ppm], [ppm/h]
RATIO = 5.0                     # plume CO2/SO2 (slant columns)
DRY = 2.1e25
SO2_ERR, X_ERR = 5e16, 0.05     # fit errors [molec cm-2], [ppm]
DIM_EVERY, DIM_FRACTION, DIM_LOSS = 5, 0.6, 0.02


def _run(seed: int = 0, clear: int = CLEAR):
    """Long results table and observations of a synthetic solar run."""
    rng = np.random.default_rng(seed)
    i = np.arange(N)
    hours = i * STEP / 3600.0
    so2 = np.where((i < clear) | (i >= N - clear), 0.0,
                   2e18 * (1.0 + 0.8 * np.sin(2 * np.pi * i / 70.0)))
    airmass = 1.5 + 0.1 * hours
    bg = BG0 + BG_SLOPE * hours
    xco2 = bg + 1e6 * RATIO * so2 / (DRY * airmass)
    dim = i % DIM_EVERY == 0
    loss = np.where(dim, 1.0 - DIM_LOSS, 1.0)
    rows = []
    obs = []
    for k in i:
        t = T0 + timedelta(seconds=STEP * k)
        sid = t.isoformat()
        obs.append({"spectrum_id": sid,
                    COL_TIME_UTC: t.replace(tzinfo=timezone.utc).isoformat(),
                    COL_VISIBLE["mir"]: DIM_FRACTION if dim[k] else 1.0})
        s = (so2[k] + rng.normal(0, SO2_ERR)) * loss[k]
        x = (xco2[k] + rng.normal(0, X_ERR)) * loss[k]
        common = dict(spectrum_id=sid, window="FIT0", varied=True, success=True,
                      rmse=0.01, r2=0.99, pres=np.nan, temp=np.nan)
        rows.append(dict(common, parameter="SO2", species="SO2", kind="GAS_PLUME",
                         value=s / 1e17, error=SO2_ERR / 1e17, scd=s, scd_error=SO2_ERR,
                         is_target=True))
        for gas, xv, xe, target in (("CO2", x, X_ERR, True),
                                    ("H2O", 2500.0 * loss[k], 20.0, False)):
            vcd = xv * 1e-6 * DRY
            rows.append(dict(common, parameter=gas, species=gas, kind="GAS_ATM",
                             value=1.0, error=0.01, scd=vcd * airmass[k],
                             scd_error=xe * 1e-6 * DRY * airmass[k], vcd=vcd,
                             vcd_error=xe * 1e-6 * DRY, airmass=airmass[k], dry_air=DRY,
                             xgas_ppm=xv, xgas_ppm_error=xe, is_target=target))
    table = ResultsTable(df=pd.DataFrame(rows))
    return table, pd.DataFrame(obs).set_index("spectrum_id"), bg, dim


@pytest.fixture(scope="module")
def run():
    table, obs, bg, dim = _run()
    comp = composition_table(table, CONFIG, series="S")
    return table, obs, bg, dim, comp, xgas_table(table, comp, obs)


class TestSelectionAndBackground:

    def test_out_of_plume_is_the_clear_stretches(self, run):
        *_, dim, _, xt = run
        i = np.arange(N)
        clear = (i < CLEAR) | (i >= N - CLEAR)
        # a few clear spectra may fall above 3σ by noise; none in the plume
        assert not xt.out_of_plume[~clear].any()
        assert xt.out_of_plume[clear].mean() > 0.95
        # the sun cut is per trace (its window's range), through valid
        for s in xt.traces:
            assert not s.valid[dim].any() and s.visible_range == "mir"

    def test_nir_window_takes_the_nir_fraction(self, run):
        table, obs, _, dim, comp, _ = run
        from plumeIR.config.objects import FitWindowConfig
        nir = FitWindowConfig(label="FIT0", wn_start=6180.0, wn_stop=6260.0,
                              atm_gases=("CO2",), plume_gases=("SO2",), plume_aero=(),
                              targets=("CO2",), polydeg=2)
        sunny_nir = obs.assign(**{COL_VISIBLE["nir"]: 1.0})
        xt = xgas_table(table, comp, sunny_nir, windows=[nir])
        s = xt.get("CO2")
        assert s.visible_range == "nir" and s.valid[dim].all()   # the MIR cut no longer applies

    def test_older_run_column_read_as_mir(self, tmp_path, run):
        from plumeIR.analysis.xgas import read_observations
        from plumeIR.series.names import WIDE_NAME
        _, obs, *_ = run
        obs.rename(columns={COL_VISIBLE["mir"]: "sun_visible_fraction"}).to_csv(tmp_path / WIDE_NAME)
        back = read_observations(tmp_path)
        assert COL_VISIBLE["mir"] in back and "sun_visible_fraction" not in back

    def test_background_recovers_the_trend(self, run):
        _, _, bg, dim, _, xt = run
        s = xt.get("CO2")
        assert s.has_background and s.target and s.window == "FIT0"
        ok = ~dim
        assert np.max(np.abs(s.background[ok] - bg[ok])) < 0.02     # ppm, against noise 0.05
        assert np.all(s.background_err[ok] < 0.02)

    def test_dimmed_spectra_are_invalid(self, run):
        *_, dim, _, xt = run
        s = xt.get("CO2")
        assert not s.valid[dim].any() and s.valid[~dim].all()
        assert np.isnan(s.values()[0][dim]).all()

    def test_delta_scd_is_the_plume(self, run):
        table, *_, dim, comp, xt = run
        d, de = xt.get("CO2").delta_scd()
        so2, _ = comp.column("SO2")
        ok = np.isfinite(d) & np.isfinite(so2)
        slope = np.polyfit(so2[ok], d[ok], 1)[0]
        assert slope == pytest.approx(RATIO, rel=0.02)

    def test_excess_ratio_and_pooled_agree(self, run):
        *_, dim, comp, xt = run
        c = apply_xgas(comp, xt)
        assert c.strategy["CO2"] == "xgas" and c.strategy["SO2"] == "zero"
        # the ambient total column loses the dimmed spectra; the plume gas keeps them
        assert not c.valid["CO2"].to_numpy()[dim].any() and c.valid["SO2"].all()
        line = series_ratios(c, "CO2", "SO2", excess=True).iloc[0]
        assert line.slope == pytest.approx(RATIO, abs=3 * line.slope_err)
        pooled = pooled_ratio(c, "CO2", "SO2", 2.0).iloc[0]
        assert pooled.slope == pytest.approx(RATIO, abs=3 * pooled.slope_err)

    def test_dimmed_spectra_wreck_a_total_column_ratio(self, run):
        # why apply_xgas masks: unmasked, the 2% common-mode loss dominates
        *_, comp, _ = run
        assert abs(pooled_ratio(comp, "CO2", "SO2", 2.0).iloc[0].slope - RATIO) > 100

    def test_frame_and_summary(self, run):
        *_, xt = run
        f = xt.to_frame()
        assert len(f) == 2 * N and set(f.gas) == {"CO2", "H2O"}
        assert {"delta_ppm", "delta_scd", "background_ppm", "out_of_plume"} <= set(f.columns)
        text = "\n".join(xgas_summary(xt))
        assert "out of plume" in text and "XCO2 (FIT0)*" in text


class TestFallbacks:

    def test_no_out_of_plume_spectra(self):
        table, obs, *_ = _run(clear=0)
        comp = composition_table(table, CONFIG)
        xt = xgas_table(table, comp, obs)
        assert not xt.out_of_plume.any() and not xt.has_background
        assert np.isnan(xt.get("CO2").delta()[0]).all()
        assert any("no spectrum out of plume" in n for n in xt.notes)
        c = apply_xgas(comp, xt)
        assert c.strategy["CO2"] == "none"
        # the pooled ratio needs no background, once the airmass term is out
        pooled = pooled_ratio(c, "CO2", "SO2", 2.0).iloc[0]
        assert pooled.slope == pytest.approx(RATIO, abs=3 * pooled.slope_err)

    def test_too_few_out_of_plume_spectra(self):
        table, obs, *_ = _run(clear=MIN_BACKGROUND_POINTS // 4)
        comp = composition_table(table, CONFIG)
        xt = xgas_table(table, comp, obs)
        assert xt.out_of_plume.any() and not xt.has_background
        assert any("fewer than" in n for n in xt.notes)

    def test_without_observations_every_spectrum_counts(self, run):
        table, *_, comp, _ = run
        xt = xgas_table(table, comp)
        assert xt.get("CO2").valid.all() and xt.time_utc.isna().all()

    def test_absolute_threshold(self, run):
        table, obs, *_, comp, xt = run
        tight = xgas_table(table, comp, obs, XgasSettings(plume_max=-1e30))
        assert not tight.out_of_plume.any()

    def test_not_a_solar_run(self, run):
        table, obs, *_, comp, _ = run
        df = table.df.drop(columns=["xgas_ppm"])
        assert xgas_table(ResultsTable(df=df), comp, obs) is None

    def test_errors(self, run):
        table, obs, *_, comp, _ = run
        with pytest.raises(PlumeIRError, match="not a target gas"):
            xgas_table(table, comp, obs, XgasSettings(reference="HCl"))
        with pytest.raises(PlumeIRError, match="degree"):
            xgas_table(table, comp, obs, XgasSettings(degree=-1))
        with pytest.raises(PlumeIRError, match="apply_xgas"):
            composition_table(table, CONFIG, background={"CO2": "xgas"})


class TestFigures:

    def test_save_xgas_figures(self, run, tmp_path):
        from plumeIR.plotting.figure_sets import save_figures, xgas_figures
        *_, xt = run
        paths = save_figures(xgas_figures(xt, "S"), tmp_path)
        assert [p.name for p in paths] == ["xgas_timeseries.png", "xgas_delta.png"]
        assert all(p.stat().st_size > 0 for p in paths)

    @pytest.mark.parametrize("color_by", ["gas", "window", "time", "visible", "plume"])
    def test_every_colouring_draws(self, run, tmp_path, color_by):
        from plumeIR.plotting.figure_sets import save_figures, xgas_figures
        *_, xt = run
        paths = save_figures(xgas_figures(xt, "S", color_by=color_by), tmp_path)
        assert len(paths) == 2 and all(p.stat().st_size > 0 for p in paths)

    def test_gas_colour_is_the_species_colour(self, run):
        from matplotlib.colors import to_rgba
        from matplotlib.figure import Figure
        from plumeIR.constants import gas_color
        from plumeIR.plotting.xgas import plot_xgas
        *_, xt = run
        ax = Figure().add_subplot()
        plot_xgas(xt, "CO2", ax=ax)
        filled = next(c for c in ax.collections if c.get_label().startswith("FIT0"))
        assert tuple(filled.get_facecolor()[0]) == pytest.approx(to_rgba(gas_color("CO2")))

    def test_one_window_on_the_scale_of_all(self, run):
        from matplotlib.figure import Figure
        from plumeIR.plotting.xgas import plot_xgas
        *_, xt = run
        both, one, none = (Figure().add_subplot() for _ in range(3))
        def windows(ax):
            return [c.get_label().split()[0] for c in ax.collections
                    if not c.get_label().startswith("_")]

        plot_xgas(xt, "CO2", ax=both)
        w = windows(both)[0]
        plot_xgas(xt, "CO2", window=w, ax=one)
        plot_xgas(xt, "CO2", window="FIT9", ax=none)
        assert windows(one) == [w]
        assert windows(none) == []
        assert one.get_ylim() == both.get_ylim() == none.get_ylim()

    def test_unknown_colouring(self, run, tmp_path):
        from plumeIR.plotting.figure_sets import save_figures, xgas_figures
        *_, xt = run
        with pytest.raises(PlumeIRError, match="color_by"):
            save_figures(xgas_figures(xt, color_by="rainbow"), tmp_path)

    def test_a_quantity_by_name(self, run, tmp_path, caplog):
        from plumeIR.plotting.figure_sets import save_figures, xgas_figures
        from plumeIR.plotting.xgas import _Coloring, check_color_by
        table, *_, xt = run
        q = QuantityTable.from_table(table, SolarGeometry(obs_height=0.5, atm_path=Path("/x")))
        name = f"{q.windows[0]}_R2"
        assert check_color_by(name, q) == name
        c = _Coloring(xt, "SO2", ["FIT0"], q)
        np.testing.assert_array_equal(c.colors.values,
                                      q.resolve("SO2", xt.spectrum_id).values)
        assert save_figures(xgas_figures(xt, color_by="SO2", quantities=q), tmp_path)
        # a comparison's series need not all have it
        assert check_color_by("FIT9_CO", q) == "gas" and "FIT9_CO" in caplog.text

    def test_no_delta_figure_without_background(self, tmp_path):
        from plumeIR.plotting.figure_sets import save_figures, xgas_figures
        table, obs, *_ = _run(clear=0)
        xt = xgas_table(table, composition_table(table, CONFIG), obs)
        assert [p.name for p in save_figures(xgas_figures(xt), tmp_path)] == ["xgas_timeseries.png"]


def test_whole_second_ids_parse():
    # isoformat() drops the fraction on a whole second; the table must still
    # read every id as a time (found on solar set 5, 2026-12-02)
    table, *_ = _run()
    df = table.df.copy()
    first = df.spectrum_id.iloc[0]
    df.loc[df.spectrum_id == first, "spectrum_id"] = "2021-08-12T13:59:59.500000"
    comp = composition_table(ResultsTable(df=df), CONFIG)
    assert not comp.time.isna().any()
