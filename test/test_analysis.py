"""
Tests for the composition analysis (``plumeIR.analysis``): the composition
table, moving-window ratios and their plots.

Validated first on the layer validation run (2026-11-16): per-run York lines
from the composition table reproduce the recorded ratios to every printed
digit (HCl/SO2 0.0357592 ± 0.00054, CO/SO2 0.00515979, CO2/SO2 7.50307 ±
0.213); moving windows of 1-10 minutes run in 0.1 s for 418 spectra.  These
tests use a synthetic run with known answers.

Run with:  pytest test/test_analysis.py -v
"""

from __future__ import annotations

import dataclasses
from datetime import datetime, timedelta
from dataclasses import replace
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from plumeIR.analysis.data import (
    BACKGROUND_KEY,
    CompositionTable, ambient_column, composition_table, default_strategy,
)
from plumeIR.analysis.ratios import moving_ratio, pooled_ratio, series_ratios, window_indices
from plumeIR.analysis.change import CONSTANT, TOO_FEW, VERDICTS, ratio_change, verdict
from plumeIR.config.objects import EmissionGeometry, FitWindowConfig, LayerGeometry, PlotConfig
from plumeIR.exceptions import PlumeIRError
from plumeIR.quantities import QuantityTable
from plumeIR.retrieval.results import ResultsTable

GEOM = LayerGeometry(pathlength=2.0, atm_temp=284.0, atm_pres=973.0,
                     plume_temp=450.0, plume_pres=973.0, plume_thickness=0.05)
WINDOWS = [
    FitWindowConfig(label="FIT0", wn_start=2450.0, wn_stop=2550.0, atm_gases=(),
                    plume_gases=("SO2",), plume_aero=(), targets=("SO2",), polydeg=2),
    FitWindowConfig(label="FIT1", wn_start=2690.0, wn_stop=2830.0, atm_gases=(),
                    plume_gases=("HCl",), plume_aero=(), targets=("HCl",), polydeg=2),
    FitWindowConfig(label="FIT3", wn_start=2020.0, wn_stop=2150.0, atm_gases=("CO2",),
                    plume_gases=("CO2",), plume_aero=(), targets=("CO2",), polydeg=2),
]
CONFIG = {"geometry": GEOM, "windows": WINDOWS, "plot": PlotConfig()}
T0 = datetime(2021, 8, 11, 1, 0, 0)
N, STEP = 300, 4.0          # spectra, seconds
GAP_AT = 200                # a 30-minute gap before this spectrum
R1, R2 = 0.03, 0.05         # HCl/SO2 before / after spectrum STEP_AT
STEP_AT = 100
HCL_OFFSET = 5e17           # a steady second source


def _times(n=N, t0=T0):
    t = [t0 + timedelta(seconds=STEP * i) for i in range(n)]
    return [ti + (timedelta(minutes=30) if i >= GAP_AT else timedelta(0))
            for i, ti in enumerate(t)]


def _results(seed=0, n=N, t0=T0, r2_low=()):
    """A long results table: SO2, HCl (ratio steps at STEP_AT), CO2 (dual)."""
    rng = np.random.default_rng(seed)
    so2 = rng.uniform(1e19, 1.5e20, n)
    ratio = np.where(np.arange(n) < STEP_AT, R1, R2)
    hcl = ratio * so2 + HCL_OFFSET
    co2 = 5.0 * so2
    co2_atm = np.full(n, 2.0e21)
    rows = []
    for i, t in enumerate(_times(n, t0)):
        sid = t.isoformat()
        r2 = 0.5 if i in r2_low else 0.99
        for w, par, sp, v, rel in (("FIT0", "SO2", "SO2", so2[i], 0.01),
                                   ("FIT1", "HCl", "HCl", hcl[i], 0.01),
                                   ("FIT3", "CO2", "CO2", co2[i], 0.02),
                                   ("FIT3", "CO2_atm", "CO2", co2_atm[i], 0.01),
                                   ("FIT0", "plume_temp", "plume_temp", 450.0, 0.01)):
            e = rel * abs(v)
            noisy = v + (rng.normal(0, e) if par in ("SO2", "HCl", "CO2") else 0.0)
            rows.append(dict(spectrum_id=sid, window=w, parameter=par, species=sp,
                             kind="GAS_PLUME", varied=True, value=noisy, error=e,
                             scd=noisy, scd_error=e, pres=973.0, temp=284.0,
                             is_target=par in ("SO2", "HCl", "CO2", "plume_temp"),
                             success=True, rmse=0.01, r2=r2))
    return ResultsTable(df=pd.DataFrame(rows))


@pytest.fixture(scope="module")
def comp():
    return composition_table(_results(), CONFIG, series="A")


class TestTable:

    def test_gases_and_provenance(self, comp):
        assert comp.gases == ["SO2", "HCl", "CO2"]          # plume_temp left out
        assert comp.window == {"SO2": "FIT0", "HCl": "FIT1", "CO2": "FIT3"}
        assert len(comp) == N and comp.time.is_monotonic_increasing

    def test_strategies_by_class(self, comp):
        # CO2 is fitted in both roles here: its target is the plume part
        assert comp.strategy == {"SO2": "zero", "HCl": "zero", "CO2": "zero"}
        assert default_strategy("CO2", GEOM, set(), None, None) == "ambient"
        assert default_strategy("H2O", GEOM, set(), None, None) == "zero"
        assert default_strategy("H2O", GEOM, set(), None, 50.0) == "ambient"
        em = EmissionGeometry.__new__(EmissionGeometry)
        assert default_strategy("CO2", em, set(), None, None) == "zero"
        assert default_strategy("CO2", object(), set(), None, None) == "none"
        # solar: a plume part has no ambient air in it
        assert default_strategy("SO2", object(), set(), None, None, plume=True) == "zero"

    def test_ambient_column(self):
        c = ambient_column("CO2", GEOM)
        assert c == pytest.approx(ambient_column("CO2", GEOM, {"CO2": 420.0}))
        assert ambient_column("CO2", GEOM, {"CO2": 840.0}) == pytest.approx(2 * c)
        assert np.isnan(ambient_column("SO2", GEOM))

    def test_live_view_uses_the_same_ambient_column(self):
        """``SeriesResults.background_column`` (the live view's ratio panels) and the
        composition table's ``ambient`` background are one computation."""
        from plumeIR.series.results import SeriesResults
        from plumeIR.units import molec_cm2_to_g_m2
        bg = {"CO2": 415.0, "CO": 0.12}
        wet = replace(GEOM, obs_rh=60.0)
        state = SeriesResults(["SO2", "CO2", "CO", "H2O", "HCl"], geometry=wet, background=bg)
        for gas in ("CO2", "CO", "H2O", "HCl", "SO2", "N2O"):
            ours = ambient_column(gas, wet, state.background_vmr)
            theirs = state.background_column(gas)
            assert (np.isnan(ours) and np.isnan(theirs)) or theirs == ours, gas
        assert state.background_column("CO2", mass=True) == pytest.approx(
            molec_cm2_to_g_m2(ambient_column("CO2", GEOM, bg), "CO2"))
        # a gas fitted in both roles: the target is the plume part
        assert SeriesResults(["CO2"], geometry=GEOM, dual={"CO2"}).background_column("CO2") == 0.0
        # and the table's ambient background is the same number
        t = composition_table(_results(), {**CONFIG, "plot": PlotConfig()},
                              background={"SO2": "zero", "HCl": "zero", "CO2": "ambient"})
        default = SeriesResults(["CO2"], geometry=GEOM)
        np.testing.assert_allclose(t.background["CO2"], default.background_column("CO2"),
                                   rtol=1e-12)

    def test_overrides(self):
        res = _results()
        t = composition_table(res, CONFIG, background={"CO2": "fitted", "HCl": "quantile"})
        np.testing.assert_allclose(t.background["CO2"], 2.0e21)
        assert t.strategy["HCl"] == "quantile"
        assert np.isfinite(t.background["HCl"]).all()
        assert (t.background["HCl"].iloc[:GAP_AT].nunique(), t.background["HCl"].iloc[GAP_AT:].nunique()) == (1, 1)
        with pytest.raises(PlumeIRError, match="unknown background"):
            composition_table(res, CONFIG, background={"SO2": "guess"})
        with pytest.raises(PlumeIRError, match="_atm"):
            composition_table(res, CONFIG, background={"SO2": "fitted"})
        with pytest.raises(PlumeIRError, match="no ambient column"):
            composition_table(res, CONFIG, background={"SO2": "ambient"})

    def test_excess(self):
        t = composition_table(_results(), CONFIG, background={"CO2": "fitted"})
        v, e = t.column("CO2", excess=True)
        np.testing.assert_allclose(v, t.raw["CO2"] - 2.0e21)
        assert (e > t.error["CO2"].to_numpy()).all()
        t2 = composition_table(_results(), CONFIG, background={"SO2": "none"})
        with pytest.raises(PlumeIRError, match="no background"):
            t2.column("SO2", excess=True)

    def test_segments_and_quality(self):
        t = composition_table(_results(r2_low=(5, 6)), CONFIG, min_r2=0.9)
        assert list(np.unique(t.segment)) == [0, 1]
        assert (t.segment[:GAP_AT] == 0).all() and (t.segment[GAP_AT:] == 1).all()
        v, _ = t.column("SO2")
        assert np.isnan(v[[5, 6]]).all() and np.isfinite(v[7])

    def test_concat_orders_and_separates_runs(self, comp):
        later = composition_table(_results(seed=1, t0=T0 + timedelta(days=1)), CONFIG, series="B")
        both = CompositionTable.concat([later, comp])
        assert len(both) == 2 * N
        assert list(pd.unique(both.series)) == ["A", "B"]
        assert len(np.unique(both.segment)) == 4


class TestRatios:

    def test_run_ratio_recovers_the_mixture(self, comp):
        # one line over a step 0.03 -> 0.05 lands between, with a large MSWD
        r = series_ratios(comp, "HCl", "SO2", by="segment")
        assert len(r) == 2
        assert r.loc[1, "slope"] == pytest.approx(R2, rel=0.02)     # after the gap: 0.05 only
        assert r.loc[1, "intercept"] == pytest.approx(HCL_OFFSET, rel=0.3)
        assert R1 < r.loc[0, "slope"] < R2 and r.loc[0, "mswd"] > 5

    def test_centred_window_follows_the_step(self, comp):
        m = moving_ratio(comp, "HCl", "SO2", 2.0).table   # 2 min = 30 spectra
        assert m.slope.iloc[20:80].median() == pytest.approx(R1, rel=0.02)
        assert m.slope.iloc[120:190].median() == pytest.approx(R2, rel=0.02)
        assert m.mswd.iloc[20:80].median() < 3                # one composition per window
        assert m.intercept.iloc[20:80].median() == pytest.approx(HCL_OFFSET, rel=0.3)

    def test_trailing_lags_by_half_a_window(self, comp):
        c = moving_ratio(comp, "HCl", "SO2", 30, unit="spectra").table.slope
        t = moving_ratio(comp, "HCl", "SO2", 30, unit="spectra", placement="trailing").table.slope
        mid = 0.5 * (R1 + R2)
        cross = lambda s: int(np.argmax(s.iloc[:GAP_AT].to_numpy() > mid))  # noqa: E731
        assert abs(cross(c) - STEP_AT) <= 3
        assert abs(cross(t) - (STEP_AT + 15)) <= 4

    def test_windows_do_not_cross_the_gap(self, comp):
        m = moving_ratio(comp, "HCl", "SO2", 60.0).table           # wider than a segment
        assert m.n.iloc[0] == GAP_AT and m.n.iloc[-1] == N - GAP_AT
        t = moving_ratio(comp, "HCl", "SO2", 10, unit="spectra", placement="trailing").table
        assert np.isnan(t.slope.iloc[GAP_AT]) and t.n.iloc[GAP_AT] == 1

    def test_background_does_not_change_the_slope(self):
        """A constant background without an error of its own moves only the
        intercept.  (One with its own error, such as ``fitted``, also changes
        the weights, and so the slope slightly.)"""
        t = composition_table(_results(), CONFIG, background={"CO2": "ambient"})
        raw = moving_ratio(t, "CO2", "SO2", 2.0).table
        exc = moving_ratio(t, "CO2", "SO2", 2.0, excess=True).table
        np.testing.assert_allclose(raw.slope, exc.slope, rtol=1e-9)
        np.testing.assert_allclose(raw.intercept - exc.intercept,
                                   ambient_column("CO2", GEOM), rtol=1e-6)

    def test_x_span_reports_leverage(self, comp):
        m = moving_ratio(comp, "HCl", "SO2", 2.0).table
        assert (m.x_span_snr.dropna() > 10).all()

    @pytest.mark.parametrize("kwargs, match", [
        (dict(width=0.0), "positive"), (dict(width=2.0, unit="hours"), "unit"),
        (dict(width=2.0, placement="ahead"), "placement"),
    ])
    def test_invalid_arguments(self, comp, kwargs, match):
        with pytest.raises(PlumeIRError, match=match):
            moving_ratio(comp, "HCl", "SO2", **kwargs)


    def test_window_indices_match_the_fitted_windows(self, comp):
        for placement in ("centred", "trailing"):
            m = moving_ratio(comp, "HCl", "SO2", 2.0, placement=placement).table
            for at in (0, 50, STEP_AT, GAP_AT - 1, GAP_AT, N - 1):
                w = window_indices(comp, at, 2.0, placement=placement)
                assert w.size == m.n.iloc[at]
                assert (comp.segment[w] == comp.segment[at]).all()
                assert at in w
        with pytest.raises(PlumeIRError, match="at must be"):
            window_indices(comp, N, 2.0)


class TestPlots:
    """Drawing into a bare ``Figure`` (Agg); no pyplot."""

    @staticmethod
    def _ax():
        from matplotlib.figure import Figure
        return Figure().add_subplot()

    def test_time_values(self, comp):
        from plumeIR.plotting.time_axis import time_values
        x, per_min = time_values(comp.time, "elapsed")
        assert per_min == 1.0 and x[0] == 0.0
        assert x[1] == pytest.approx(STEP / 60.0)
        xc, per_min_c = time_values(comp.time, "clock")
        assert per_min_c == pytest.approx(1 / 1440)
        assert (xc[1] - xc[0]) / per_min_c == pytest.approx(STEP / 60.0, rel=1e-6)
        xi, none = time_values(pd.DatetimeIndex([pd.NaT, pd.NaT]), "clock")
        assert none is None and list(xi) == [0.0, 1.0]
        with pytest.raises(PlumeIRError, match="time must be"):
            time_values(comp.time, "utc")

    def test_moving_ratio_breaks_at_the_gap(self, comp):
        from plumeIR.plotting.analysis import plot_moving_ratio
        ax = self._ax()
        mr = moving_ratio(comp, "HCl", "SO2", 2.0)
        plot_moving_ratio(mr, time="elapsed", reference=0.04, reference_err=0.001, ax=ax)
        curve = next(l for l in ax.get_lines() if l.get_label().startswith("2 min"))
        y = np.asarray(curve.get_ydata(), float)
        assert y.size == N + 1 and np.isnan(y[GAP_AT])          # one break, at the gap
        np.testing.assert_allclose(np.delete(y, GAP_AT), mr.table.slope, equal_nan=True)
        assert any(l.get_label().startswith("series 0.04") for l in ax.get_lines())
        assert "HCl" in ax.get_ylabel() and ax.get_xlabel() == "Elapsed time [min]"

    def test_window_quality(self, comp):
        from plumeIR.plotting.analysis import plot_window_quality
        mr = moving_ratio(comp, "HCl", "SO2", 2.0)
        ax = self._ax()
        plot_window_quality(mr, "mswd", ax=ax)
        assert ax.get_yscale() == "log"
        ax = self._ax()
        plot_window_quality(mr, "x_span_snr", ax=ax)
        assert ax.get_ylim()[0] == 0
        with pytest.raises(PlumeIRError, match="which"):
            plot_window_quality(mr, "r2", ax=ax)

    @pytest.mark.parametrize("unit, width", [("minutes", 2.0), ("spectra", 31)])
    @pytest.mark.parametrize("placement", ["centred", "trailing"])
    def test_window_extent_matches_the_fitted_windows(self, comp, unit, width, placement):
        from plumeIR.analysis.ratios import window_extent, window_indices
        mr = moving_ratio(comp, "HCl", "SO2", width, unit=unit, placement=placement)
        ext = window_extent(mr)
        for i in (0, 5, 100, GAP_AT - 1, GAP_AT, N - 1):
            w = window_indices(comp, i, width, unit=unit, placement=placement)
            assert (ext["first"][i], ext["last"][i]) == (w[0], w[-1])
        # Cut short only at the ends of the two segments, never in the middle.
        short = ext["cut_short"].to_numpy()
        assert short[0] and not short[100] and short[GAP_AT]
        assert short[GAP_AT - 1] == (placement == "centred")
        assert window_extent(mr.select(comp.segment == 1))["cut_short"].iloc[0]

    def test_moving_ratio_marks_its_window(self, comp):
        from matplotlib.colors import to_rgba

        from plumeIR.analysis.ratios import window_extent
        from plumeIR.plotting.analysis import (
            CUT_SHORT_LABEL, SCALE_BAR_COLOR, SELECTED_WINDOW_ALPHA, plot_moving_ratio,
        )
        from plumeIR.plotting.time_axis import time_values
        mr = moving_ratio(comp, "HCl", "SO2", 2.0)
        fig, ax = plot_moving_ratio(mr, time="elapsed", selected=100)
        assert ax.figure is fig
        # The scale bar: two minutes long, ending at the last spectrum.
        bar = next(l for l in ax.get_lines() if l.get_linewidth() == 2.0)
        assert to_rgba(bar.get_color()) == to_rgba(SCALE_BAR_COLOR)
        x = bar.get_xdata()
        assert x[1] - x[0] == pytest.approx(2.0)
        assert x[1] == pytest.approx(time_values(comp.time, "elapsed")[0].max())
        assert any(t.get_text().startswith("window 2 min") for t in ax.texts)
        # Hatched ends: two per segment, one legend entry.
        hatched = [p for p in ax.patches if p.get_hatch()]
        assert len(hatched) == 4
        assert ax.get_legend_handles_labels()[1].count(CUT_SHORT_LABEL) == 1
        # The selected point's window, shaded.
        ext = window_extent(mr).iloc[100]
        xs, _ = time_values(comp.time, "elapsed")
        shade = next(p for p in ax.patches if not p.get_hatch()
                     and p.get_alpha() == SELECTED_WINDOW_ALPHA)
        x0, x1 = shade.get_x(), shade.get_x() + shade.get_width()
        assert (x0, x1) == pytest.approx((xs[ext["first"]], xs[ext["last"]]))
        # All three marks can be turned off.
        _, bare = plot_moving_ratio(mr, scale_bar=False, cut_short=False)
        assert not bare.patches and not bare.texts

    def test_plots_make_their_own_figure(self, comp):
        from matplotlib.figure import Figure

        from plumeIR.plotting.analysis import (
            plot_series_ratios, plot_window_quality, plot_window_scatter,
        )
        mr = moving_ratio(comp, "HCl", "SO2", 2.0)
        for fig, ax in (plot_window_quality(mr),
                        plot_series_ratios(series_ratios(comp, "HCl", "SO2", by="segment")),
                        plot_window_scatter(comp, mr, 100)):
            assert isinstance(fig, Figure) and ax.figure is fig

    def test_run_ratios_one_point_per_run(self, comp):
        from plumeIR.plotting.analysis import plot_series_ratios
        ax = self._ax()
        table = series_ratios(comp, "HCl", "SO2", by="segment")
        plot_series_ratios(table, time="elapsed", ax=ax)
        line = ax.containers[0].lines[0]
        x = np.asarray(line.get_xdata(), float)
        np.testing.assert_allclose(line.get_ydata(), table.slope)
        # each point sits at the middle of its segment's span
        mid0 = 0.5 * (GAP_AT - 1) * STEP / 60.0
        assert x[0] == pytest.approx(mid0)
        assert len(ax.texts) == 2 and ax.texts[0].get_text().startswith("MSWD")

    def test_window_scatter_draws_the_fitted_line(self, comp):
        from plumeIR.plotting.analysis import plot_window_scatter
        mr = moving_ratio(comp, "HCl", "SO2", 2.0)
        at = 50
        ax = self._ax()
        plot_window_scatter(comp, mr, at, ax=ax)
        line = next(l for l in ax.get_lines() if l.get_label().startswith("ODR"))
        x, y = (np.asarray(v, float) for v in line.get_data())
        row = mr.table.iloc[at]
        np.testing.assert_allclose(y, row.intercept + row.slope * x)
        other = composition_table(_results(n=N - 10), CONFIG)
        with pytest.raises(PlumeIRError, match="rows"):
            plot_window_scatter(other, mr, at, ax=ax)

    def test_color_is_the_retrieved_quantity(self, comp):
        from plumeIR.plotting.moving_ratios import _colors
        table = _results()
        colors, _ = _colors(comp, "HCl", QuantityTable.from_table(table, GEOM))
        np.testing.assert_array_equal(colors.values, table.species_series("HCl").to_numpy())
        assert _colors(comp, "rainbow", None) == (None, False)      # logged, not raised

    @pytest.mark.parametrize("color_by", ["species", "time", "visible", "plume", "none", "hcl", "FIT0_R2", "CH4"])
    def test_colored_window_scatter(self, comp, tmp_path, color_by):
        from plumeIR.plotting.figure_sets import ratio_figures, save_figures
        out = save_figures(ratio_figures(
            comp, pairs=[("HCl", "SO2")], color_by=color_by,
            quantities=QuantityTable.from_table(_results(), GEOM)), tmp_path)
        assert all(p.is_file() for p in out)

    def test_poorly_constrained_windows_do_not_set_the_axis(self, comp):
        from dataclasses import replace
        from matplotlib.figure import Figure
        from plumeIR.plotting.analysis import plot_moving_ratio, limit_to_constrained
        mr = moving_ratio(comp, "HCl", "SO2", 2.0)

        ax = Figure().add_subplot()
        plot_moving_ratio(mr, ax=ax)
        before = ax.get_ylim()
        assert limit_to_constrained(ax, [mr]) == 0
        assert ax.get_ylim() == before          # nothing poor: left alone

        table = mr.table.copy()
        good = np.flatnonzero(np.isfinite(table["slope"]))
        for at, slope in zip(good[:2], (-300.0, 0.04)):      # one off the axis, one only its band
            table.loc[at, ["slope", "slope_err"]] = slope, 2e5
        ax = Figure().add_subplot()
        bad = replace(mr, table=table)
        plot_moving_ratio(bad, ax=ax)
        assert limit_to_constrained(ax, [bad], include=(0.5, np.nan)) == 1
        lo, hi = ax.get_ylim()
        assert -1 < lo < 0.04 and 0.5 < hi < 1
        assert any("1 poorly constrained window off" in t.get_text() for t in ax.texts)

    def test_noise_does_not_set_the_series_axis(self, comp):
        from dataclasses import replace
        from matplotlib.figure import Figure
        from plumeIR.analysis.ratios import pooled_ratio, window_spread
        from plumeIR.plotting.analysis import (
            plot_series_ratios, limit_series_axis, well_constrained,
        )
        mr = moving_ratio(comp, "HCl", "SO2", 2.0)
        line = series_ratios(comp, "HCl", "SO2", by="segment")
        pooled = pooled_ratio(comp, "HCl", "SO2", 2.0, by="segment")

        def limits(m):
            ax = Figure().add_subplot()
            sp = window_spread(m, by="segment")
            plot_series_ratios(line, spread=sp, pooled=pooled, ax=ax)
            n = limit_series_axis(ax, line, sp, window_spread(well_constrained(m), by="segment"),
                                  pooled)
            return n, ax.get_ylim()

        assert limits(mr)[0] == 0
        table = mr.table.copy()
        at = np.flatnonzero(np.isfinite(table["slope"]) & (table["segment"] == 0))
        # a fifth of the segment's windows wild, with errors to match
        table.loc[at[::5], ["slope", "slope_err"]] = 300.0, 2e5
        n, (lo, hi) = limits(replace(mr, table=table))
        assert n == 1 and -1 < lo < hi < 1
        good = well_constrained(replace(mr, table=table)).table["slope"]
        assert good.iloc[at[::5]].isna().all()
        assert good.max() < 1 and good.notna().sum() > len(table) / 2

    def test_sun_fraction_missing_warns(self, comp, tmp_path, caplog):
        from plumeIR.plotting.figure_sets import ratio_figures, save_figures
        save_figures(ratio_figures(comp, pairs=[("HCl", "SO2")], color_by="visible"), tmp_path)
        assert "visible" in caplog.text

    def test_ratio_figures(self, comp, tmp_path):
        from plumeIR.plotting.figure_sets import ratio_figures, save_figures
        from plumeIR.plotting.moving_ratios import default_pairs
        assert default_pairs(comp) == [("HCl", "SO2"), ("CO2", "SO2")]
        with pytest.raises(PlumeIRError, match="reference"):
            default_pairs(comp, "CO")
        out = save_figures(ratio_figures(comp, pairs=[("HCl", "SO2")], widths=(1.0, 2.0)),
                           tmp_path)
        names = sorted(p.name for p in out)
        # two segments, one run: the per-segment figure is written
        assert names == ["analysis_ratio_HCl_SO2.png", "analysis_series.png",
                         "analysis_window_HCl_SO2.png", "window_quality_HCl_SO2.png"]
        assert (tmp_path / "diagnostics" / "window_quality_HCl_SO2.png").is_file()
        assert all(p.stat().st_size > 0 for p in out)


@pytest.fixture(scope="module")
def two_days(comp):
    """Run A and a run B a day later."""
    later = composition_table(_results(seed=1, t0=T0 + timedelta(days=1)), CONFIG, series="B")
    return CompositionTable.concat([comp, later])


class TestRuns:
    """Comparing runs: each run's line with the spread of its window slopes;
    moving-window curves drawn per run."""

    def test_select(self, two_days):
        mr = moving_ratio(two_days, "HCl", "SO2", 2.0)
        sub = mr.select(two_days.series == "B")
        assert len(sub.table) == N and (sub.table.series == "B").all()
        pd.testing.assert_frame_equal(
            sub.table, mr.table[mr.table.series == "B"].reset_index(drop=True))
        with pytest.raises(PlumeIRError, match="mask"):
            mr.select(np.ones(3, bool))

    def test_window_spread(self, comp, two_days):
        from plumeIR.analysis.ratios import window_spread
        mr = moving_ratio(comp, "HCl", "SO2", 2.0)
        sp = window_spread(mr, by="segment")
        assert list(sp.index) == [0, 1]
        # segment 0 holds the step 0.03 -> 0.05, segment 1 only 0.05
        assert sp.loc[0, "lower"] == pytest.approx(R1, rel=0.05)
        assert sp.loc[0, "upper"] == pytest.approx(R2, rel=0.05)
        assert sp.loc[1, "upper"] - sp.loc[1, "lower"] < 0.1 * (R2 - R1)
        assert sp.loc[1, "n_windows"] == N - GAP_AT
        s = mr.table.slope.iloc[:GAP_AT]
        assert sp.loc[0, "median"] == pytest.approx(s.median())
        both = window_spread(moving_ratio(two_days, "HCl", "SO2", 2.0))
        assert list(both.index) == ["A", "B"]
        with pytest.raises(PlumeIRError, match="quantiles"):
            window_spread(mr, quantiles=(0.9, 0.1))
        with pytest.raises(PlumeIRError, match="by"):
            window_spread(mr, by="day")

    def test_run_plot_draws_the_spread(self, two_days):
        from matplotlib.figure import Figure

        from plumeIR.analysis.ratios import window_spread
        from plumeIR.plotting.analysis import plot_series_ratios
        mr = moving_ratio(two_days, "HCl", "SO2", 2.0)
        table, sp = series_ratios(two_days, "HCl", "SO2"), window_spread(mr)
        ax = Figure().add_subplot()
        plot_series_ratios(table, spread=sp, spread_label="spread", ax=ax)
        bars = next(c for c in ax.collections if c.get_label() == "spread")
        ends = np.array([seg[:, 1] for seg in bars.get_segments()])
        np.testing.assert_allclose(ends, sp[["lower", "upper"]].to_numpy())
        with pytest.raises(PlumeIRError, match="indexed"):
            plot_series_ratios(table, spread=window_spread(mr, by="segment"), ax=ax)

    def test_figures_per_run(self, two_days, tmp_path):
        from plumeIR.plotting.figure_sets import ratio_figures, save_figures
        out = save_figures(ratio_figures(two_days, pairs=[("HCl", "SO2")]), tmp_path)
        assert sorted(p.name for p in out) == ["analysis_ratio_HCl_SO2_run01.png",
                                               "analysis_ratio_HCl_SO2_run02.png",
                                               "analysis_series.png",
                                               "analysis_window_HCl_SO2.png",
                                               "window_quality_HCl_SO2_run01.png",
                                               "window_quality_HCl_SO2_run02.png"]
        with pytest.raises(PlumeIRError, match="widths"):
            save_figures(ratio_figures(two_days, widths=()), tmp_path)


class TestPooled:
    """The pooled (within-window) ratio against a background that follows
    the plume level slowly, as measured on the validation run."""

    @staticmethod
    def _drifting():
        """SO2 level rising over the run; HCl background following it."""
        res = _results(seed=3)
        df = res.df.copy()
        sids = df.spectrum_id.unique()
        level = np.linspace(1.0, 2.0, sids.size)          # slow, over the whole run
        k = dict(zip(sids, level))
        f = df.spectrum_id.map(k).to_numpy()
        so2 = df.parameter == "SO2"
        hcl = df.parameter == "HCl"
        so2_val = dict(zip(df.spectrum_id[so2], df.value[so2] * f[so2]))
        new_so2 = (df.value[so2] * f[so2]).to_numpy()
        # one ratio (R2) throughout; the HCl background follows the level
        base = df.spectrum_id[hcl].map(so2_val).to_numpy()
        new_hcl = (R2 * base + 3e18 * f[hcl]
                   + np.random.default_rng(4).normal(0, df.error[hcl].to_numpy()))
        for col in ("value", "scd"):
            df.loc[so2, col] = new_so2
            df.loc[hcl, col] = new_hcl
        return composition_table(ResultsTable(df=df), CONFIG, series="A")

    def test_pooled_follows_the_within_ratio(self):
        comp = self._drifting()
        run = series_ratios(comp, "HCl", "SO2", by="segment")
        pooled = pooled_ratio(comp, "HCl", "SO2", 1.0, by="segment")
        assert list(pooled.index) == [0, 1]
        for k in (0, 1):
            assert pooled.loc[k, "slope"] == pytest.approx(R2, rel=0.02)
            assert pooled.loc[k, "n_windows"] >= 2
        assert run.loc[0, "slope"] > R2 * 1.03                 # the single line is biased

    def test_windows_respect_min_points_and_segments(self, comp):
        p = pooled_ratio(comp, "HCl", "SO2", 2.0, by="segment")
        # 2-minute windows of 4 s spectra: 30 per window, never across the gap
        assert p.loc[0, "n_windows"] == int(np.ceil(GAP_AT / 30))
        p8 = pooled_ratio(comp, "HCl", "SO2", 10, unit="spectra", min_points=11)
        assert np.isnan(p8.iloc[0].slope) and p8.iloc[0].n_windows == 0
        with pytest.raises(PlumeIRError, match="by"):
            pooled_ratio(comp, "HCl", "SO2", 2.0, by="day")

    def test_run_plot_draws_pooled(self, two_days):
        from matplotlib.figure import Figure

        from plumeIR.plotting.analysis import plot_series_ratios
        table = series_ratios(two_days, "HCl", "SO2")
        pooled = pooled_ratio(two_days, "HCl", "SO2", 2.0)
        ax = Figure().add_subplot()
        plot_series_ratios(table, pooled=pooled, pooled_label="pooled", ax=ax)
        c = next(c for c in ax.containers if c.get_label() == "pooled")
        np.testing.assert_allclose(c.lines[0].get_ydata(), pooled.slope)
        with pytest.raises(PlumeIRError, match="pooled"):
            plot_series_ratios(table, pooled=pooled_ratio(two_days, "HCl", "SO2", 2.0,
                                                           by="segment"), ax=ax)


class TestComponents:
    """The weighted multi-gas component fit (validated 2026-11-16: two gases reproduce York and the pooled
    ratio to 3e-10 with χ²/dof equal to the MSWD; jackknife errors match
    Monte Carlo scatter to 0.97-1.05; two synthetic sources show as a rank-2
    drop of 1.5e5 against 398 for noise, the fitted plane holding both to
    0.07°)."""

    GASES = ["SO2", "HCl", "CO", "CO2"]
    VENT = np.array([1.0, 0.035, 0.005, 7.5])

    @classmethod
    def _table(cls, X, E):
        t = pd.DatetimeIndex(pd.Timestamp(T0) + pd.to_timedelta(np.arange(len(X)) * STEP, "s"))
        df = lambda a: pd.DataFrame(a, columns=cls.GASES)  # noqa: E731
        return CompositionTable(time=t, spectrum_id=np.array([str(x) for x in t]),
                                series=np.array(["S"] * len(X)), segment=np.zeros(len(X), int),
                                raw=df(X), error=df(E), background=df(np.zeros_like(X)),
                                background_error=df(np.zeros_like(X)),
                                valid=df(np.ones_like(X, bool)),
                                strategy={g: "zero" for g in cls.GASES},
                                window={g: "FIT" for g in cls.GASES})

    @classmethod
    def _draw(cls, seed, *, drift=0.0, second=0.0, n=300):
        rng = np.random.default_rng(seed)
        level = 1.0 + 0.4 * np.arange(n) / n
        true = np.outer(8e19 * level * rng.uniform(0.4, 1.6, n), cls.VENT)
        true += np.array([0, 4e17, 3e17, 1.27e21])
        true += np.outer(drift * (level - 1.0), [0, 1.0, 0.2, 300.0]) * 1e18
        true[:, 1] += second * rng.gamma(2.0, 0.5, n)          # an HCl-only source
        E = np.broadcast_to([1e18, 3e16, 1e17, 6.25e19], true.shape).copy()
        return cls._table(true + rng.normal(0, E), E)

    def test_too_few_spectra_raise_insufficient_data(self):
        """A run of a few spectra (set 1 of 2021-08-12, 6 spectra) has no
        window of MIN_POINTS: a named error, not a failed fit (2026-12-03)."""
        from plumeIR.analysis.components import composition, rank_table
        from plumeIR.exceptions import InsufficientDataError
        t = self._draw(3, n=6)
        with pytest.raises(InsufficientDataError, match="no window holds"):
            composition(t, intercept="window", width=2.0, jackknife=False)
        with pytest.raises(InsufficientDataError):
            rank_table(t, intercept="window", width=2.0)

    def test_analyse_flag_skips_a_short_run(self, monkeypatch, tmp_path, caplog):
        """``--analyse`` on a run too short to analyse warns and exits 0."""
        import plumeIR.cli.analyse as cli
        from plumeIR.cli.main import analyse
        from plumeIR.exceptions import InsufficientDataError

        def short(*args, **kwargs):
            raise InsufficientDataError("2 of 6 spectra have every gas valid")
        monkeypatch.setattr(cli, "run_analysis", short)
        with caplog.at_level("WARNING"):
            assert analyse(tmp_path, plots=False) == 0
        assert "No composition analysis" in caplog.text

    def test_two_gases_are_york(self, comp):
        from plumeIR.analysis.components import composition
        pr = pooled_ratio(comp, "HCl", "SO2", 2.0)
        win = composition(comp, ["SO2", "HCl"], intercept="window", width=2.0, jackknife=False)
        assert win.ratios.ratio["HCl"] == pytest.approx(pr.iloc[0].slope, rel=1e-8)
        assert win.fit.reduced_chi2 == pytest.approx(pr.iloc[0].mswd, rel=1e-8)
        from plumeIR.regression import york_fit
        t = self._draw(1)
        one = composition(t, ["SO2", "HCl"], intercept="group", jackknife=False)
        f = york_fit(*(t.column(g)[0] for g in ("SO2", "HCl")),
                     t.column("SO2")[1], t.column("HCl")[1])
        assert one.ratios.ratio["HCl"] == pytest.approx(f.slope, rel=1e-8)
        assert one.fit.reduced_chi2 == pytest.approx(f.mswd, rel=1e-8)

    def test_window_offsets_absorb_a_drifting_background(self):
        from plumeIR.analysis.components import composition
        t = self._draw(2, drift=1.0)
        win = composition(t, intercept="window", width=2.0)
        grp = composition(t, intercept="group")
        hcl = lambda c: c.ratios.ratio["HCl"] / self.VENT[1] - 1  # noqa: E731
        assert abs(hcl(win)) < 3 * win.ratios.ratio_err["HCl"] / self.VENT[1]
        assert hcl(grp) > 3 * grp.ratios.ratio_err["HCl"] / self.VENT[1]
        assert win.ratios.loc["SO2", "ratio"] == 1.0 and win.reference == "SO2"

    def test_rank_table_counts_sources(self):
        from plumeIR.analysis.components import rank_table
        one = rank_table(self._draw(3), intercept="window", width=2.0)
        two = rank_table(self._draw(3, second=1.5e18), intercept="window", width=2.0)
        assert list(one.index) == [0, 1, 2, 3]
        # one source: rank 2 removes about what noise would
        assert one.loc[2, "delta_chi2"] == pytest.approx(one.loc[2, "delta_dof"], rel=0.3)
        assert one.loc[1, "reduced_chi2"] == pytest.approx(1.0, abs=0.15)
        # two sources: rank 2 removes far more, and fits to the noise
        assert two.loc[2, "delta_chi2"] > 50 * two.loc[2, "delta_dof"]
        assert two.loc[2, "reduced_chi2"] == pytest.approx(1.0, abs=0.15)

    def test_rank_two_plane_holds_both_sources(self):
        from plumeIR.analysis.components import fit_components
        t = self._draw(4, second=1.5e18)
        X = t.raw.to_numpy()
        E = t.error.to_numpy()
        f = fit_components(X, E, 2, groups=np.zeros(len(X), int), intercept="group")
        s = E[0]
        Q, _ = np.linalg.qr(f.loadings / s[:, None])
        for v in (self.VENT, np.array([0.0, 1.0, 0.0, 0.0])):
            u = (v / s) / np.linalg.norm(v / s)
            assert np.linalg.norm(Q.T @ u) > np.cos(np.radians(1.0))

    @pytest.mark.parametrize("intercept", ["group", "window"])
    @pytest.mark.parametrize("r", [0.0, 0.4])
    def test_ratio_covariance_is_the_odr_error(self, intercept, r):
        """Profiled χ² curvature against York's closed form (2004): 1.5-4e-4
        apart, York's being a first-order formula."""
        from plumeIR.analysis.mlpca import fit_components, ratio_covariance
        from plumeIR.analysis.ratios import window_labels
        from plumeIR.regression import york_fit, york_fit_grouped
        t = self._draw(6)
        x, sx = t.column("SO2")
        y, sy = t.column("HCl")
        X, E = np.column_stack([x, y]), np.column_stack([sx, sy])
        groups = np.zeros(len(x), int) if intercept == "group" else window_labels(t, 2.0)
        C = (None if r == 0 else
             np.broadcast_to(np.array([[1.0, r], [r, 1.0]]), (len(x), 2, 2)).copy())
        f = fit_components(X, E, 1, groups=groups, intercept=intercept, corr=C)
        rho, cov = ratio_covariance(X, E, f, 0, groups=groups, corr=C)
        ref = (york_fit(x, y, sx, sy, r) if intercept == "group"
               else york_fit_grouped(x, y, sx, sy, groups, r))
        assert rho[0] == 1.0 and cov[0, 0] == 0.0
        assert rho[1] == pytest.approx(ref.slope, rel=1e-9)
        assert np.sqrt(cov[1, 1]) == pytest.approx(ref.slope_err_internal, rel=1e-3)

    def test_ratio_covariance_refuses(self):
        from plumeIR.analysis.mlpca import fit_components, ratio_covariance
        t = self._draw(6)
        X, E = (np.column_stack([t.column(g)[k] for g in self.GASES]) for k in (0, 1))
        g = np.zeros(len(X), int)
        f2 = fit_components(X, E, 2, groups=g, intercept="group")
        with pytest.raises(PlumeIRError, match="rank-1"):
            ratio_covariance(X, E, f2, 0, groups=g)
        f1 = fit_components(X, E, 1, groups=g, intercept="group")
        with pytest.raises(PlumeIRError, match="reference"):
            ratio_covariance(X, E, f1, 7, groups=g)

    def test_errors_are_realistic(self):
        from plumeIR.analysis.components import composition
        c = composition(self._draw(5))                    # one offset per series
        assert c.fit.intercept == "group" and "n_blocks" not in c.ratios
        err = c.ratios.ratio_err["HCl"]
        assert 2e-5 < err < 2e-4                   # Monte Carlo scatter ≈ 6e-5
        # independent errors: the jackknife (an option) sees about the same
        jk = composition(self._draw(5), jackknife=True).ratios
        assert jk.n_blocks.iloc[0] == 20
        assert jk.ratio_err_jk["HCl"] == pytest.approx(err, rel=0.5)

    def test_formal_errors_are_the_odr_for_two_gases(self, comp):
        from plumeIR.analysis.components import composition
        line = series_ratios(comp, "HCl", "SO2").iloc[0]
        c = composition(comp, ["SO2", "HCl"])
        assert c.ratios.ratio["HCl"] == pytest.approx(line.slope, rel=1e-7)
        assert c.ratios.ratio_err["HCl"] == pytest.approx(line.slope_err, rel=0.05)

    def test_formal_errors_are_calibrated(self):
        """Honest errors: each species' reduced χ² is 1 on average, and the
        ratios scatter by their error (measured over 200 draws: 1.00-1.01)."""
        from plumeIR.analysis.components import _matrix, composition, species_scatter
        r, R, S = [], [], []
        for s in range(40):
            t = self._draw(1000 + s)
            c = composition(t)
            X, E = _matrix(t, self.GASES, False)
            r.append(species_scatter(X, E, c.fit, np.zeros(len(t), int)))
            R.append(c.ratios.ratio.to_numpy()[1:])
            S.append(c.ratios.ratio_err.to_numpy()[1:])
        np.testing.assert_allclose(np.mean(r, axis=0), 1.0, atol=0.05)
        np.testing.assert_allclose(np.std(R, axis=0) / np.median(S, axis=0), 1.0, atol=0.25)

    def test_each_species_errors_follow_its_own_scatter(self):
        """One species far noisier than its errors say widens its own ratio's
        error, not the others' (one scale for the fit would spread it)."""
        from plumeIR.analysis.components import composition
        t = self._draw(5)
        rng = np.random.default_rng(2)
        raw = t.raw.copy()
        raw["HCl"] = raw["HCl"] + rng.normal(0, 4 * t.error["HCl"].to_numpy())
        noisy = composition(CompositionTable(**{**t.__dict__, "raw": raw})).ratios
        clean = composition(t).ratios
        assert noisy.ratio_err["HCl"] > 2 * clean.ratio_err["HCl"]
        assert noisy.ratio_err["CO"] == pytest.approx(clean.ratio_err["CO"], rel=0.2)

    def test_refusals(self, comp):
        from plumeIR.analysis.components import composition, fit_components
        with pytest.raises(PlumeIRError, match="two species"):
            composition(comp, ["SO2"])
        with pytest.raises(PlumeIRError, match="reference"):
            composition(comp, ["SO2", "HCl"], reference="CO")
        X = np.ones((10, 3)); E = np.ones((10, 3))
        with pytest.raises(PlumeIRError, match="rank"):
            fit_components(X, E, 3)
        with pytest.raises(PlumeIRError, match="needs groups"):
            fit_components(X, E, 1)
        with pytest.raises(PlumeIRError, match="intercept"):
            fit_components(X, E, 1, intercept="day")

    def test_moving_composition_of_two_gases_is_the_moving_ratio(self, comp):
        from plumeIR.analysis.components import moving_composition
        for placement in ("centred", "trailing"):
            mc = moving_composition(comp, 2.0, ["SO2", "HCl"], placement=placement)
            mr = moving_ratio(comp, "HCl", "SO2", 2.0, placement=placement).table
            v, e = mc.ratio("HCl")
            np.testing.assert_allclose(v, mr.slope, rtol=1e-7, equal_nan=True)
            np.testing.assert_allclose(mc.table.reduced_chi2, mr.mswd, rtol=1e-7,
                                       equal_nan=True)
            # formal errors, each gas by its own scatter: near the ODR's
            ok = np.isfinite(e) & np.isfinite(mr.slope_err)
            assert ok.mean() > 0.9
            assert np.median(e[ok] / mr.slope_err[ok]) == pytest.approx(1.0, abs=0.3)
        assert (mc.ratio("SO2")[0][np.isfinite(v)] == 1.0).all()
        with pytest.raises(KeyError):
            mc.ratio("CO")

    def test_moving_composition_follows_a_step(self):
        from plumeIR.analysis.components import moving_composition
        t = self._draw(6)
        X = t.raw.copy()
        X.iloc[150:, 1] *= 0.05 / 0.035          # HCl/SO2 steps up halfway (bg 4e17 kept small)
        t2 = self._table(X.to_numpy(), t.error.to_numpy())
        mc = moving_composition(t2, 2.0)
        v, e = mc.ratio("HCl")
        assert np.nanmedian(v[30:120]) == pytest.approx(0.035, rel=0.03)
        assert np.nanmedian(v[180:270]) == pytest.approx(0.05, rel=0.03)
        assert np.nanmedian(mc.ratio("CO2")[0]) == pytest.approx(7.5, rel=0.03)
        assert (e[np.isfinite(e)] > 0).all() and np.isfinite(e[30:270]).mean() > 0.95

    def test_component_plots_draw(self):
        from matplotlib.figure import Figure

        from plumeIR.analysis.components import (
            composition, moving_composition, normalised_residuals, rank_table,
        )
        from plumeIR.plotting.components import (
            plot_moving_composition, plot_rank, plot_ratio_estimates, plot_residuals,
        )
        t = self._draw(7, second=1.5e18)
        ax = Figure().add_subplot()
        mc = moving_composition(t, 2.0, jackknife_blocks=0)
        plot_moving_composition(mc, "HCl", time="elapsed", ax=ax)
        np.testing.assert_allclose(ax.get_lines()[0].get_ydata(), mc.ratio("HCl")[0])
        ax = Figure().add_subplot()
        rt = rank_table(t, intercept="group")
        plot_rank(rt, ax=ax)
        assert [p.get_height() for p in ax.patches] == pytest.approx(rt.delta_chi2.dropna().tolist())
        c = composition(t, intercept="group", jackknife=False)
        res = normalised_residuals(t, c)
        assert res["HCl"].std() > 3 * res["CO"].std()       # the second source is in HCl
        plot_residuals(res, t.time, "HCl", ax=Figure().add_subplot())
        plot_ratio_estimates({"a": (1.0, 0.1), "b": (1.1, 0.2)}, ax=Figure().add_subplot())

    def test_fractions_sum_to_one_with_errors(self):
        from plumeIR.analysis.components import composition, moving_composition
        t = self._draw(8)
        c = composition(t, intercept="window", width=2.0)
        assert c.ratios.fraction.sum() == pytest.approx(1.0, rel=1e-12)
        true = self.VENT / self.VENT.sum()
        np.testing.assert_allclose(c.ratios.fraction.to_numpy(), true, rtol=0.03)
        assert (c.ratios.fraction_err > 0).all()
        # fraction errors come from the copies, not the ratios: SO2's ratio has
        # no error (it is the reference), its fraction does
        assert np.isclose(c.ratios.ratio_err["SO2"], 0) and c.ratios.fraction_err["SO2"] > 0
        mc = moving_composition(t, 2.0)
        F = np.column_stack([mc.fraction(g)[0] for g in self.GASES])
        ok = np.isfinite(F).all(axis=1)
        np.testing.assert_allclose(F[ok].sum(axis=1), 1.0, rtol=1e-12)
        assert np.isfinite(mc.fraction("CO2")[1][ok]).mean() > 0.95

    def test_fraction_plots_draw(self):
        from matplotlib.figure import Figure

        from plumeIR.analysis.components import composition, moving_composition
        from plumeIR.plotting.components import plot_stacked_fractions
        t = self._draw(9)
        mc = moving_composition(t, 2.0)
        ax = Figure().add_subplot()
        plot_stacked_fractions(mc, ax=ax)
        assert ax.get_yscale() == "log" and ax.get_ylim()[1] == 1.0
        # bottom to top by median fraction: CO, HCl, SO2, CO2
        assert [h.get_label() for h in ax.collections
                if not h.get_label().startswith("_")] == ["$CO$", "$HCl$", "$SO_2$", "$CO_2$"]
        ax = Figure().add_subplot()
        plot_stacked_fractions(mc, log=False, order=["SO2", "HCl", "CO", "CO2"], ax=ax)
        assert ax.get_ylim() == (0.0, 1.0)

    def test_minor_gases_split_at_the_largest_gap(self):
        from plumeIR.plotting.components import minor_gases
        f = pd.Series({"H2O": 0.909, "CO2": 0.0764, "SO2": 0.0138, "HF": 5.8e-4,
                       "HCl": 5.1e-4, "CO": 9.0e-5})
        assert minor_gases(f) == ["HF", "HCl", "CO"]
        assert minor_gases(f, 0.05) == ["SO2", "HF", "HCl", "CO"]
        assert minor_gases(f, 1e-4) == []                    # one gas cannot be "other"
        assert minor_gases(f[["H2O", "CO2"]]) == []
        # at least two go into "other": the c-d gap (4 decades) is not
        # allowed, so the split falls at the largest remaining one (a-b)
        assert minor_gases(pd.Series({"a": 0.9, "b": 0.09, "c": 0.0099, "d": 1e-6})) \
            == ["b", "c", "d"]

    def test_donut_labels_every_gas(self):
        from matplotlib.figure import Figure

        from plumeIR.analysis.components import composition
        from plumeIR.plotting.components import plot_composition_donut
        t = self._draw(10)
        c = composition(t, intercept="window", width=2.0, jackknife=False)
        ax = Figure().add_subplot()
        plot_composition_donut(c, legend=True, ax=ax)
        # outer ring: CO2, SO2, other (HCl + CO); inner ring: HCl, CO
        assert len(ax.patches) == 5
        other = c.ratios.fraction[["HCl", "CO"]].sum()
        assert ax.patches[2].theta2 - ax.patches[2].theta1 == pytest.approx(360 * other)
        inner = ax.patches[3:]
        share = c.ratios.fraction["HCl"] / other
        assert inner[0].theta2 - inner[0].theta1 == pytest.approx(360 * share)
        text = " ".join(x.get_text() for x in ax.texts).replace("\n", " ")
        for gas, name in (("CO2", "$CO_2$"), ("SO2", "$SO_2$"), ("HCl", "$HCl$"), ("CO", "$CO$")):
            assert name in text, gas                     # every gas is labelled
            assert f"{100 * c.ratios.fraction[gas]:.3g}%" in text
        assert "other" in text
        assert len(ax.get_legend().get_texts()) == 4
        # nothing to split: one ring, no "other"
        ax = Figure().add_subplot()
        plot_composition_donut(c, threshold=1e-9, ax=ax)
        assert len(ax.patches) == 4 and "other" not in " ".join(x.get_text() for x in ax.texts)

    def test_donut_skips_a_negative_fraction(self, caplog):
        """A species that falls as the plume rises has no slice, but is named."""
        import dataclasses
        import logging

        from matplotlib.figure import Figure

        from plumeIR.analysis.components import composition
        from plumeIR.plotting.components import plot_composition_donut
        c = composition(self._draw(10), intercept="window", width=2.0, jackknife=False)
        ratios = c.ratios.copy()
        ratios.loc["CO", "fraction"] = -abs(ratios.loc["CO", "fraction"])
        c = dataclasses.replace(c, ratios=ratios)
        ax = Figure().add_subplot()
        with caplog.at_level(logging.WARNING, logger="plumeIR.plotting.components"):
            plot_composition_donut(c, threshold=1e-9, ax=ax)
        assert len(ax.patches) == 3                      # CO2, SO2, HCl; no CO slice
        text = " ".join(x.get_text() for x in ax.texts)
        assert "not drawn" in text and "$CO$" in text
        assert "CO not drawn" in caplog.text


class TestReport:
    """The analysis of finished runs as tables, summary, figures and the
    ``plumeIR analyse`` command (checked 2026-11-16 on the layer validation
    and example runs: 7 s for one run, 12 s for two, figures read)."""

    @staticmethod
    def _analysis(seed=11, label="runA", t0=T0):
        from plumeIR.analysis.report import AnalysisSettings, analyse_table
        t = TestComponents._draw(seed)
        t = CompositionTable(**{**t.__dict__,
                                "time": t.time - t.time[0] + pd.Timestamp(t0),
                                "series": np.array([label] * len(t))})
        return analyse_table(t, label, Path("/nowhere") / label, AnalysisSettings())

    def test_analyse_table(self):
        a = self._analysis()
        assert a.reference == "SO2" and a.gases == TestComponents.GASES
        r = a.ratios
        assert np.isnan(r.loc["SO2", "series_line"]) and r.fraction.sum() == pytest.approx(1.0)
        # each column is the function it names; the series line's error is the ODR's
        line = series_ratios(a.comp, "HCl", "SO2").iloc[0]
        assert r.loc["HCl", "series_line"] == pytest.approx(line.slope)
        assert r.loc["HCl", "series_line_err"] == pytest.approx(line.slope_err)
        change = ratio_change(a.comp, "HCl", "SO2", 2.0).iloc[0]
        assert r.loc["HCl", "chi2_dof"] == pytest.approx(change.chi2_dof)
        assert r.loc["HCl", "change"] == change.change
        assert r.loc["HCl", "all_gas"] == pytest.approx(0.035, rel=0.03)
        assert r.loc["HCl", "window_p05"] < line.slope < r.loc["HCl", "window_p95"]
        # pooled ratio and jackknife errors only when asked for
        assert not {"pooled", "series_line_err_jk"} & set(r.columns)

    def test_pooled_is_an_option(self):
        from dataclasses import replace
        from plumeIR.analysis.report import POOLED, AnalysisSettings, analyse_table, analysis_summary
        a = self._analysis()
        p = analyse_table(a.comp, a.label, a.results_dir, AnalysisSettings(pooled=True))
        r = p.ratios
        assert set(POOLED) <= set(r.columns)
        pr = pooled_ratio(a.comp, "HCl", "SO2", 2.0).iloc[0]
        assert r.loc["HCl", "pooled"] == pytest.approx(pr.slope)
        assert r.loc["HCl", "pooled_err_jk"] == pytest.approx(pr.slope_err_jk)
        assert r.loc["HCl", "series_line_err_jk"] == pytest.approx(
            series_ratios(a.comp, "HCl", "SO2", jackknife_width=2.0).iloc[0].slope_err_jk)
        # the series line is the same either way
        np.testing.assert_allclose(r.series_line, a.ratios.series_line)
        assert "pooled" in analysis_summary([p], AnalysisSettings(pooled=True))
        assert "pooled" not in analysis_summary([a], AnalysisSettings())

    def test_full_sun_ratios(self):
        """Solar: ratios of the full-sun spectra beside those of every spectrum."""
        from plumeIR.analysis.report import (
            AnalysisSettings, _with_full_sun, analysis_summary,
        )
        from dataclasses import replace
        a = self._analysis()
        st = AnalysisSettings()
        everything = _with_full_sun(a, np.ones(len(a.comp), bool), st)
        others = everything.drop(index=a.reference)
        np.testing.assert_allclose(others.full_sun_line, others.series_line)
        assert (others.full_sun_change == others.change).all()
        assert "full_sun_pooled" not in everything
        mask = np.arange(len(a.comp)) % 2 == 0
        half = replace(a, ratios=_with_full_sun(a, mask, st))
        assert (half.ratios.drop(index=a.reference).full_sun_n <= mask.sum()).all()
        assert a.comp.valid.to_numpy().sum() > 0          # the table itself is untouched
        assert "full sun" in analysis_summary([half], st)
        assert "full sun" not in analysis_summary([a], st)
        none = _with_full_sun(a, np.zeros(len(a.comp), bool), st)
        assert none.full_sun_line.isna().all()

    def test_analyse_table_refuses(self):
        from plumeIR.analysis.report import AnalysisSettings, analyse_table
        t = TestComponents._draw(12)
        with pytest.raises(PlumeIRError, match="are not targets"):
            analyse_table(t, "x", Path("."), AnalysisSettings(gases=("SO2", "HF")))
        with pytest.raises(PlumeIRError, match="reference"):
            analyse_table(t, "x", Path("."), AnalysisSettings(gases=("SO2", "HCl"),
                                                              reference="CO"))
        with pytest.raises(PlumeIRError, match="at least two"):
            analyse_table(t, "x", Path("."), AnalysisSettings(gases=("SO2",)))

    def test_exclude_leaves_a_species_out(self, caplog):
        """--exclude names what is left out; nothing is inferred (2026-11-19)."""
        import logging

        from plumeIR.cli.analyse import build_parser
        from plumeIR.analysis.report import AnalysisSettings, analyse_table
        t = TestComponents._draw(12)
        a = analyse_table(t, "x", Path("."), AnalysisSettings(exclude=("CO",)))
        assert "CO" not in a.gases and "CO" not in a.ratios.index
        assert a.ratios.fraction.sum() == pytest.approx(1.0)
        # absent from this run's targets (a comparison of several): a warning
        with caplog.at_level(logging.WARNING, logger="plumeIR.analysis.report"):
            a = analyse_table(t, "x", Path("."), AnalysisSettings(exclude=("WATER",)))
        assert a.gases == TestComponents.GASES and "excluded ['WATER']" in caplog.text
        args = build_parser().parse_args(["run", "--exclude", "WATER", "ICE"])
        assert tuple(args.exclude) == ("WATER", "ICE")
        assert build_parser().parse_args(["run"]).exclude == ()

    def test_path_tracer_is_left_out(self):
        """Solar N2O as an ambient gas measures the path (developer, 2026-12-08)."""
        from types import SimpleNamespace

        from plumeIR.analysis.report import AnalysisSettings, analysis_summary, path_tracers
        from plumeIR.config.objects import SolarGeometry
        solar = SolarGeometry(obs_height=0.5, atm_path=Path("/x"))

        def config(geometry, plume=("SO2", "HCl")):
            return {"geometry": geometry, "windows": [SimpleNamespace(plume_gases=list(plume))]}

        species = ["SO2", "HCl", "N2O"]
        assert path_tracers(config(solar), species) == ("N2O",)
        assert path_tracers(config(solar, ("SO2", "N2O")), species) == ()     # plume
        assert path_tracers(config(GEOM), species) == ()                      # layer
        assert path_tracers(config(solar), ["SO2", "HCl"]) == ()
        assert path_tracers(config(solar), ["SO2", "N2O"]) == ()      # nothing would be left
        from dataclasses import replace
        a = replace(self._analysis(), tracers=("N2O",))
        assert "left out        N2O" in analysis_summary([a], AnalysisSettings())

    def test_overview_steps_through_the_analysis_windows(self, tmp_path):
        from plumeIR.analysis.ratios import window_indices
        from plumeIR.analysis.report import AnalysisSettings
        from plumeIR.layouts.overview import AnalysisView
        a = self._analysis()
        v = AnalysisView.from_analysis(a, AnalysisSettings())
        st = v.windows
        sel = lambda: v.view.selected
        # the whole series: the analysis's own numbers
        assert sel() is None and len(st.indices(None)) == len(a.comp)
        assert st.line("HCl").slope == pytest.approx(a.ratios.loc["HCl", "series_line"])
        text = "\n".join(st.summary())
        assert f"{a.ratios.loc['HCl', 'series_line']:.4g}" in text
        assert a.ratios.loc["HCl", "change"] in text
        assert not any("ooled" in line for line in st.summary())
        assert v.scatter_axes[0].texts[0].get_text().startswith("series line")
        # a window: the one in moving_composition.csv
        assert v.key("right") and sel() == 0
        assert v.key("pagedown")
        k = sel()
        dt = a.comp.seconds()
        assert dt[k] >= dt[0] + 120 > dt[k - 1]
        np.testing.assert_array_equal(st.indices(k), window_indices(a.comp, k, 2.0))
        row = a.moving.table.iloc[k]
        assert st.fractions(k).loc["HCl", "fraction"] == row["HCl_frac"]
        assert st.line("HCl", k).slope == st.moving["HCl"].table["slope"].iloc[k]
        assert len(v._shades) == len(v.time_axes)
        assert v.scatter_axes[0].texts[0].get_text().startswith("window")
        assert v.key("pageup") and sel() == 0
        assert v.key("end") and v.key("right") and sel() == len(a.comp) - 1
        # a click on a time panel, not on a scatter
        import matplotlib.dates as mdates
        x = mdates.date2num(a.comp.time[30])
        assert v.click(v.time_axes[0], x) and sel() == 30
        assert not v.click(v.scatter_axes[0], x)
        assert v.key("w") and sel() is None and not v._shades
        assert not v.key("s")                   # Matplotlib's
        assert v.save(tmp_path / "o.png").stat().st_size > 0

    def test_overview_state_is_frozen_and_replaced(self):
        import dataclasses

        from plumeIR.analysis.report import AnalysisSettings
        from plumeIR.analysis.windows import AnalysisWindows
        from plumeIR.layouts.overview_state import OverviewState
        w = AnalysisWindows(self._analysis(), AnalysisSettings())
        view = OverviewState()
        with pytest.raises(dataclasses.FrozenInstanceError):
            view.selected = 3
        assert view.step(w, 1).selected == 0 and view.selected is None
        assert view.select(w, 10 ** 6).selected == len(w) - 1        # clipped
        assert view.step(w, -1).selected == len(w) - 1               # from the series, its end

    def test_overview_without_a_composition_in_the_window(self):
        from dataclasses import replace

        from plumeIR.analysis.report import AnalysisSettings
        from plumeIR.analysis.windows import AnalysisWindows
        from plumeIR.layouts.overview import AnalysisView
        from plumeIR.layouts.overview_state import OverviewState
        a = self._analysis()
        t = a.moving.table.copy()
        t.loc[5, [c for c in t if c.endswith("_frac")]] = np.nan
        a = replace(a, moving=replace(a.moving, table=t))
        v = AnalysisView(AnalysisWindows(a, AnalysisSettings()), OverviewState(5))
        v._draw_donut(v.donut_axes[0], window=True)
        assert "no composition" in v.donut_axes[0].texts[0].get_text()

    def test_write_and_figures(self, tmp_path):
        from plumeIR.analysis.report import (
            AnalysisSettings, analysis_summary, write_analysis,
        )
        from plumeIR.layouts.overview import overview_figures
        from plumeIR.plotting.figure_sets import analysis_figures, save_figures
        one = [self._analysis()]
        s = AnalysisSettings()
        paths = write_analysis(one, tmp_path / "one", s, {"plumeIR": "test"})
        assert sorted(p.name for p in paths) == ["analysis.txt", "moving_composition.csv",
                                                 "rank.csv", "ratios.csv"]
        ratios = pd.read_csv(tmp_path / "one" / "ratios.csv", index_col=[0, 1])
        assert ratios.loc[("runA", "HCl"), "series_line"] == pytest.approx(
            one[0].ratios.loc["HCl", "series_line"], rel=1e-5)
        assert ratios.loc[("runA", "HCl"), "change"] == one[0].ratios.loc["HCl", "change"]
        text = analysis_summary(one, s)
        assert "no H2O target: dry gases" in text and "χ²/dof" in text
        figs = save_figures({**overview_figures(one, s), **analysis_figures(one, s)},
                            tmp_path / "one")
        names = {p.name for p in figs}
        assert {"overview.png", "composition.png", "analysis_ratio_HCl_SO2.png"} <= names
        assert tmp_path / "one" / "diagnostics" / "rank.png" in figs
        assert "composition_series.png" not in names
        # two runs, overlapping in time: one subfolder each, compared in run order
        two = [self._analysis(11, "runA"), self._analysis(13, "runB")]
        figs = save_figures({**overview_figures(two, s), **analysis_figures(two, s)},
                            tmp_path / "two")
        rel = {str(p.relative_to(tmp_path / "two")) for p in figs}
        assert {"runA/composition.png", "runB/composition.png", "composition_series.png",
                "ratios_series.png"} <= rel

    def test_cli(self, tmp_path, monkeypatch, capsys):
        import plumeIR.cli.analyse as cli
        from plumeIR.cli.main import main as plumeir_main
        runs = [tmp_path / "runA", tmp_path / "runB"]
        for r in runs:
            r.mkdir()
        import plumeIR.analysis.report as report
        monkeypatch.setattr(report, "analyse_series", lambda dirs, settings: [
            self._analysis(11 + 2 * i, Path(d).name) for i, d in enumerate(dirs)])
        # one run: written to RUN/analysis; dispatched from the plumeIR command
        assert plumeir_main(["analyse", str(runs[0]), "--no-plots"]) == 0
        assert (runs[0] / "analysis" / "analysis.txt").is_file()
        assert "plumeIR composition analysis" in capsys.readouterr().out
        # several runs need --output-dir
        with pytest.raises(SystemExit):
            cli.main([str(r) for r in runs])
        assert cli.main([*map(str, runs), "--output-dir", str(tmp_path / "out"),
                         "--no-plots"]) == 0
        assert (tmp_path / "out" / "ratios.csv").is_file()
        for bad in (["--width", "0", str(runs[0])], [str(tmp_path / "missing")]):
            with pytest.raises(SystemExit):
                cli.main(bad)


class TestCumulativeFractions:
    """Edges of the stacked fractions and their errors: propagated from the
    fractions' covariance (since 2026-12-12), or from jackknife copies
    (2026-11-16)."""

    @pytest.mark.parametrize("blocks", [0, 8])
    def test_cumulative_errors(self, blocks):
        from plumeIR.analysis.components import moving_composition
        t = TestComponents._draw(14)
        mc = moving_composition(t, 2.0, jackknife_blocks=blocks)
        if blocks:
            assert mc.replicates.shape == (len(t), 8, 4) and mc.covariance is None
        else:
            assert mc.covariance.shape == (len(t), 4, 4) and mc.replicates is None
        order = ["CO", "HCl", "SO2", "CO2"]
        cum, err = mc.cumulative_fraction(order)
        ok = np.isfinite(err[:, 0])
        assert ok.mean() > 0.95
        f, e = mc.fraction("CO")
        np.testing.assert_allclose(cum[:, 0], f, equal_nan=True)
        np.testing.assert_allclose(err[ok, 0], e[ok], rtol=1e-10)    # the bottom edge is CO alone
        np.testing.assert_allclose(cum[ok, -1], 1.0, rtol=1e-12)
        assert np.nanmax(err[:, -1]) < 1e-12                          # the top edge is 1
        # correlated, not added: CO+HCl's error is not the sum of their errors
        _, e_hcl = mc.fraction("HCl")
        assert not np.allclose(err[ok, 1], (e + e_hcl)[ok])
        with pytest.raises(KeyError):
            mc.cumulative_fraction(["CO", "HCl"])

    def test_stacked_plot_draws_edges_and_strips(self):
        from matplotlib.figure import Figure

        from plumeIR.analysis.components import moving_composition
        from plumeIR.plotting.components import STACK_ALPHA, plot_stacked_fractions
        t = TestComponents._draw(15)
        ax = Figure().add_subplot()
        plot_stacked_fractions(moving_composition(t, 2.0), ax=ax)
        bands = [c for c in ax.collections if c.get_label() and not c.get_label().startswith("_")]
        assert len(bands) == 4 and all(b.get_alpha() == STACK_ALPHA for b in bands)
        assert len(ax.collections) == 4 + 3 and len(ax.get_lines()) == 3   # 3 inner edges
        assert all(line.get_color() == "white" for line in ax.get_lines())   # over the strips
        assert all(line.get_zorder() > c.get_zorder() for line in ax.get_lines()
                   for c in ax.collections)
        from dataclasses import replace
        ax = Figure().add_subplot()
        plot_stacked_fractions(replace(moving_composition(t, 2.0), covariance=None),
                               alpha=1.0, ax=ax)
        assert len(ax.collections) == 4                      # no errors, no strips


class TestRatioChange:
    """Whether a ratio changes along a series (developer, 2026-12-12)."""

    @staticmethod
    def _scaled(t, factor):
        raw = t.raw.copy()
        raw["HCl"] = raw["HCl"] * factor
        return CompositionTable(**{**t.__dict__, "raw": raw})

    def test_one_ratio_passes_at_the_stated_rate(self):
        """With one composition and honest errors, p < 0.05 about 5% of the time."""
        p = [ratio_change(TestComponents._draw(s), "HCl", "SO2", 2.0).iloc[0]
             for s in range(40)]
        rejected = np.mean([r.p_windows < 0.05 for r in p])
        assert rejected <= 0.125                  # 2 of 40 expected
        assert all(r.windows >= 5 for r in p)
        assert np.mean([r.chi2_dof for r in p]) == pytest.approx(1.0, abs=0.15)

    def test_a_drift_with_time_is_named(self):
        t = TestComponents._draw(5)
        frac = np.arange(len(t)) / len(t)
        r = ratio_change(self._scaled(t, 1.0 + 0.3 * frac), "HCl", "SO2", 2.0).iloc[0]
        assert r.p_windows < 1e-3 and r.rho_time > 0.8 and r.p_time < 0.01
        assert "changes with time" in r.change
        flat = ratio_change(t, "HCl", "SO2", 2.0).iloc[0]
        assert flat.change == CONSTANT

    def test_errors_far_too_large_do_not_swamp_the_test(self):
        """Points scattering far less than their errors (an aerosol held at
        zero): the window errors are scaled down no further than honest errors
        allow, so one ratio still reads as one ratio."""
        t = TestComponents._draw(5)
        error = t.error.copy()
        error["HCl"] = error["HCl"] * 1e3
        r = ratio_change(CompositionTable(**{**t.__dict__, "error": error}),
                         "HCl", "SO2", 2.0).iloc[0]
        assert r.chi2_dof < 5 and r.change == CONSTANT

    def test_too_few_windows(self):
        r = ratio_change(TestComponents._draw(5), "HCl", "SO2", 20.0).iloc[0]
        assert r.windows < 5 and r.change == TOO_FEW and np.isnan(r.chi2_dof)

    def test_against_a_given_slope(self):
        t = TestComponents._draw(5)
        line = series_ratios(t, "HCl", "SO2").iloc[0].slope
        same = ratio_change(t, "HCl", "SO2", 2.0, slope=line).iloc[0]
        assert same.chi2_dof == pytest.approx(ratio_change(t, "HCl", "SO2", 2.0).iloc[0].chi2_dof)
        off = ratio_change(t, "HCl", "SO2", 2.0, slope=1.2 * line).iloc[0]
        assert off.chi2_dof > same.chi2_dof

    def test_verdict(self):
        assert verdict(4, 1e-9, 1e-9, 1e-9) == TOO_FEW
        assert verdict(10, 0.5, 0.5, 0.5) == CONSTANT
        assert verdict(10, 0.01, 0.5, np.nan) == "varies, without a trend"
        assert verdict(10, 0.5, 0.01, 0.5) == "changes with time"
        assert verdict(10, 0.5, 0.5, 0.01) == "changes with plume level"
        assert verdict(10, 0.5, 0.01, 0.01) == "changes with time and plume level"
        assert set(VERDICTS) >= {verdict(10, a, b, c) for a in (0.01, 0.5)
                                 for b in (0.01, 0.5) for c in (0.01, 0.5)}


class TestHonestErrors:
    """Block-jackknife errors of the run line and the pooled ratio
    (validated 2026-11-16: calibrated on synthetic
    data, error / scatter 0.94-1.00 with independent or AR(1) noise; on the
    validation run 1.4-1.9× York's)."""

    def test_columns_and_quoted_error(self, comp):
        from plumeIR.analysis.ratios import quoted_error
        assert np.isnan(series_ratios(comp, "HCl", "SO2").slope_err_jk).all()   # an option
        rr = series_ratios(comp, "HCl", "SO2", jackknife_width=2.0)  # 11 two-minute blocks
        assert {"slope_err_jk", "n_blocks"} <= set(rr.columns)
        assert rr.n_blocks.iloc[0] == 11 and np.isfinite(rr.slope_err_jk).all()
        np.testing.assert_allclose(quoted_error(rr), rr.slope_err_jk)
        seg = series_ratios(comp, "HCl", "SO2", by="segment", jackknife_width=2.0)  # 7 and 4 blocks
        assert list(seg.n_blocks) == [7, 4] and np.isnan(seg.slope_err_jk.iloc[1])
        assert quoted_error(seg)[1] == seg.slope_err.iloc[1]
        none = series_ratios(comp, "HCl", "SO2", jackknife_width=None)
        assert np.isnan(none.slope_err_jk).all()
        np.testing.assert_allclose(quoted_error(none), none.slope_err)     # falls back to York
        pr = pooled_ratio(comp, "HCl", "SO2", 2.0)
        assert np.isfinite(pr.slope_err_jk).all()
        # the York columns are unchanged: the validation record still holds
        np.testing.assert_allclose(none.slope, rr.slope)

    def test_too_few_blocks(self, comp):
        rr = series_ratios(comp, "HCl", "SO2", jackknife_width=20.0)     # 1-2 blocks per segment
        assert np.isnan(rr.slope_err_jk).all() and (rr.n_blocks < 5).all()

    def test_jackknife_is_calibrated_on_independent_noise(self):
        rng = np.random.default_rng(21)
        t = TestComponents._draw(16)
        x_true = t.raw["SO2"].to_numpy()
        sx, sy = t.error["SO2"].to_numpy(), t.error["HCl"].to_numpy()
        slopes, jk = [], []
        for _ in range(150):
            X = t.raw.copy()
            X["SO2"] = x_true + rng.normal(0, sx)
            X["HCl"] = 0.035 * x_true + 4e17 + rng.normal(0, sy)
            tt = TestComponents._table(X.to_numpy(), t.error.to_numpy())
            r = series_ratios(tt, "HCl", "SO2", jackknife_width=2.0).iloc[0]
            slopes.append(r.slope)
            jk.append(r.slope_err_jk)
        assert np.median(jk) / np.std(slopes) == pytest.approx(1.0, abs=0.2)

    def test_one_gas_with_aerosols_is_analysed_by_mass(self, monkeypatch, tmp_path):
        """An emission-like run (SO2 plus an aerosol, 2026-11-16): ratios and
        fractions by mass; no molar fractions; an aerosol-only table fails."""
        import types

        import plumeIR.series.folder as output
        from plumeIR.analysis.report import AnalysisSettings, analyse_series, analysis_summary
        df = _results().df
        so2 = df[df.parameter == "SO2"]
        noise = 1 + 0.02 * np.random.default_rng(5).normal(size=len(so2))
        aero = so2.assign(parameter="H2SO4_aq", species="H2SO4_aq", kind="AERO_PLUME",
                          scd=so2.scd * 1e-19 * noise, scd_error=so2.scd_error * 2e-19,
                          value=so2.value * 1e-19 * noise, error=so2.error * 2e-19)
        wt = so2.assign(parameter="wt_H2SO4_aq", species="H2SO4_aq", kind="AERO_PLUME",
                        value=0.65, error=np.nan, scd=np.nan, scd_error=np.nan,
                        is_target=False, varied=False)
        table = ResultsTable(df=pd.concat([so2, aero, wt], ignore_index=True))
        (tmp_path / "em").mkdir()
        monkeypatch.setattr(output, "read_results_folder", lambda d, **kw: types.SimpleNamespace(
            results_dir=Path(d), table=table, config=CONFIG))
        (a,) = analyse_series([tmp_path / "em"])
        # the acid as moles: 0.65 of the particle mass, over the molar mass of H2SO4
        from plumeIR import species
        expect = species.component_columns("H2SO4_aq", aero.scd.to_numpy(), 0.65)["H2SO4"]
        np.testing.assert_allclose(np.sort(a.comp.raw["H2SO4_aq"].to_numpy()), np.sort(expect),
                                   rtol=1e-12)
        assert a.molar_gases == ["SO2"] and a.aerosols == ["H2SO4_aq"]
        assert a.ratios.loc["H2SO4_aq", "unit"] == "mol/mol"          # acid moles
        text = analysis_summary([a], AnalysisSettings())
        assert "mass fraction (of every" in text and "molar fraction (of" not in text
        monkeypatch.setattr(output, "read_results_folder", lambda d, **kw: types.SimpleNamespace(
            results_dir=Path(d), table=ResultsTable(df=aero), config=CONFIG))
        with pytest.raises(PlumeIRError, match="at least two species"):
            analyse_series([tmp_path / "em"])



class TestMass:
    """Aerosols (g m⁻²) beside gases: mass ratios, mass fractions
    (2026-11-16; checked on the example run, H2SO4/SO2 0.0062 g/g by every
    estimator, the gas ratios moved ≤ 0.1% by adding it)."""

    H2SO4_PER_SO2 = 0.02            # g g⁻¹

    @classmethod
    def _table(cls, seed=31):
        from plumeIR.analysis.data import mass_factor
        t = TestComponents._draw(seed)
        cols = [*TestComponents.GASES, "ASH"]
        X, E = t.raw.copy(), t.error.copy()
        so2_mass = X["SO2"].to_numpy() * mass_factor("SO2")
        rng = np.random.default_rng(seed)
        e = 0.01 * np.median(so2_mass) * cls.H2SO4_PER_SO2
        X["ASH"] = cls.H2SO4_PER_SO2 * so2_mass + rng.normal(0, e, len(X))
        E["ASH"] = e
        df = lambda a: pd.DataFrame(a, columns=cols)  # noqa: E731
        n = len(X)
        return CompositionTable(
            time=t.time, spectrum_id=t.spectrum_id, series=t.series, segment=t.segment,
            raw=df(X[cols].to_numpy()), error=df(E[cols].to_numpy()),
            background=df(np.zeros((n, 5))), background_error=df(np.zeros((n, 5))),
            valid=df(np.ones((n, 5), bool)), strategy={g: "zero" for g in cols},
            window={g: "FIT" for g in cols})

    def test_species_and_mass_columns(self):
        from plumeIR.analysis.data import mass_factor
        t = self._table()
        assert t.gases == TestComponents.GASES and t.aerosols == ["ASH"]
        assert t.species == [*TestComponents.GASES, "ASH"]
        v, _ = t.column("SO2", mass=True)
        np.testing.assert_allclose(v, t.raw["SO2"] * mass_factor("SO2"))
        np.testing.assert_allclose(t.column("ASH", mass=True)[0], t.column("ASH")[0])
        assert mass_factor("SO2") == pytest.approx(64.066 * 1e4 / 6.02214076e23, rel=1e-3)

    def test_mass_ratio_is_automatic_for_aerosols(self):
        from plumeIR.analysis.ratios import mass_ratio
        t = self._table()
        assert mass_ratio(t, "ASH", "SO2") and not mass_ratio(t, "HCl", "SO2")
        p = pooled_ratio(t, "ASH", "SO2", 2.0).iloc[0]
        assert p.slope == pytest.approx(self.H2SO4_PER_SO2, rel=0.02)
        m = moving_ratio(t, "ASH", "SO2", 2.0)
        assert m.mass and np.nanmedian(m.table.slope) == pytest.approx(self.H2SO4_PER_SO2,
                                                                         rel=0.03)

    def test_mass_fractions(self):
        from plumeIR.analysis.components import composition, moving_composition
        from plumeIR.analysis.data import mass_factor
        t = self._table()
        c = composition(t, intercept="window", width=2.0)
        r = c.ratios
        assert r.loc["ASH", "unit"] == "g/g" and r.loc["HCl", "unit"] == "mol/mol"
        assert r.loc["ASH", "ratio"] == pytest.approx(self.H2SO4_PER_SO2, rel=0.03)
        assert np.isnan(r.loc["ASH", "fraction"])
        assert r.fraction.sum() == pytest.approx(1.0)
        assert r.mass_fraction.sum() == pytest.approx(1.0)
        m = TestComponents.VENT * np.array([mass_factor(g) for g in TestComponents.GASES])
        m = np.append(m, self.H2SO4_PER_SO2 * m[0])
        np.testing.assert_allclose(r.mass_fraction, m / m.sum(), rtol=0.05)
        assert (r.mass_fraction_err > 0).all()
        # The linearised fraction errors equal samples of the ratios pushed
        # through the same map; an aerosol's loading ratio is ~1e-20 in
        # column units (a fixed finite-difference floor once broke this).
        from plumeIR.analysis.components import _derive, _matrix, _propagate, _split_fit
        species = [*TestComponents.GASES, "ASH"]
        g = composition(t)
        X, E = _matrix(t, species, False)
        rho, cov, _, _ = _split_fit(X, E, None, np.zeros(len(X), int), "group", species, 0)
        fe = _propagate(rho, cov, species, 0)
        np.testing.assert_allclose(fe["mfrac_err"], g.ratios.mass_fraction_err)
        rng = np.random.default_rng(0)
        draws = rng.multivariate_normal(rho, cov, 4000)
        _, _, mf = _derive(draws, species, 0)
        np.testing.assert_allclose(fe["mfrac_err"], mf.std(axis=0), rtol=0.1)
        # aerosols stay out of the gas fit: the gas ratios are those without
        # them, the aerosol's is its ODR line to the reference
        gases_only = composition(t, TestComponents.GASES).ratios
        np.testing.assert_allclose(g.ratios.ratio[TestComponents.GASES], gases_only.ratio)
        np.testing.assert_allclose(g.ratios.ratio_err[TestComponents.GASES], gases_only.ratio_err)
        line = series_ratios(t, "ASH", "SO2").iloc[0]
        assert g.ratios.loc["ASH", "ratio"] == pytest.approx(line.slope, rel=1e-6)
        assert g.ratios.loc["ASH", "ratio_err"] == pytest.approx(line.slope_err, rel=0.01)
        assert g.ratios.loc["ASH", "scatter"] == pytest.approx(line.mswd, rel=1e-6)
        assert list(g.fit.gases) == TestComponents.GASES
        mc = moving_composition(t, 2.0)
        assert mc.molar_species == TestComponents.GASES
        order = ["ASH", "CO", "HCl", "SO2", "CO2"]
        cum, _ = mc.cumulative_fraction(order, mass=True)
        ok = np.isfinite(cum[:, -1])
        np.testing.assert_allclose(cum[ok, -1], 1.0)
        with pytest.raises(KeyError):
            mc.cumulative_fraction(order)                    # molar: gases only

    def test_source_count_is_of_the_gases(self, tmp_path):
        """Aerosols condense from plume and ambient H2O, so they are left out
        of the source count and reported by their scatter (developer,
        2026-12-12)."""
        from plumeIR.analysis.components import rank_table
        from plumeIR.analysis.report import (
            AnalysisSettings, analyse_table, analysis_summary, write_analysis,
        )
        t = self._table()
        st = AnalysisSettings()
        a = analyse_table(t, "s", tmp_path, st)
        pd.testing.assert_frame_equal(a.rank, rank_table(t, TestComponents.GASES,
                                                         intercept="group"))
        assert (a.ratios.scatter > 0).all()
        assert a.ratios.loc["ASH", "scatter"] == pytest.approx(
            a.composition.ratios.loc["ASH", "scatter"])
        text = analysis_summary([a], st)
        assert "of the gases" in text and "aerosols        MSWD of each line" in text
        # one gas: no source count, but the analysis still runs and writes
        one = analyse_table(t, "s", tmp_path, AnalysisSettings(gases=("SO2", "ASH")))
        assert one.rank is None
        assert "no source count" in analysis_summary([one], st)
        write_analysis([one], tmp_path / "out", st)
        assert (tmp_path / "out" / "rank.csv").exists()

    def test_mass_plots(self):
        from matplotlib.figure import Figure

        from plumeIR.analysis.components import composition, moving_composition
        from plumeIR.plotting.components import plot_composition_donut, plot_stacked_fractions
        t = self._table()
        c = composition(t, intercept="window", width=2.0, jackknife=False)
        ax = Figure().add_subplot()
        plot_composition_donut(c, mass=True, ax=ax)
        n_mass = len(ax.patches)
        ax = Figure().add_subplot()
        plot_composition_donut(c, ax=ax)                     # molar: the aerosol is not in it
        assert n_mass == len(ax.patches) + 1
        mc = moving_composition(t, 2.0, jackknife_blocks=0)
        ax = Figure().add_subplot()
        plot_stacked_fractions(mc, mass=True, ax=ax)
        bands = [b for b in ax.collections if not b.get_label().startswith("_")]
        assert ax.get_ylabel().startswith("Mass") and len(bands) == 5


class TestCorrelatedErrors:
    """Error correlation of species fitted in one window (validated 2026-11-18:
    the general component fit equals the diagonal one to 2e-12 at negligible
    correlation and York with per-point ρ to 5e-10; with ρ = ±0.7 it is
    unbiased and its χ²/dof is 1.00)."""

    GASES = ["SO2", "CO", "CO2"]

    @classmethod
    def _table(cls, seed=5, n=240, rho=-0.7, strategy="zero"):
        """CO and CO2 in one window, errors correlated at ``rho``; SO2 apart."""
        rng = np.random.default_rng(seed)
        t = pd.DatetimeIndex(pd.Timestamp(T0) + pd.to_timedelta(np.arange(n) * STEP, "s"))
        so2 = 8e19 * rng.uniform(0.3, 1.7, n)
        true = np.column_stack([so2, 0.005 * so2 + 3e17, 7.5 * so2 + 1.27e21])
        E = np.broadcast_to([1e18, 1e17, 6.25e19], true.shape).copy()
        C = np.array([[1, 0, 0], [0, 1, rho], [0, rho, 1]])
        L = np.linalg.cholesky(C * np.outer(E[0], E[0]))
        X = true + rng.standard_normal((n, 3)) @ L.T
        df = lambda a: pd.DataFrame(a, columns=cls.GASES)  # noqa: E731
        bkg = np.zeros_like(X) if strategy == "zero" else np.tile([0, 3e17, 1.27e21], (n, 1))
        return CompositionTable(
            time=t, spectrum_id=np.array([str(x) for x in t]), series=np.array(["S"] * n),
            segment=np.zeros(n, int), raw=df(X), error=df(E), background=df(bkg),
            background_error=df(np.where(bkg > 0, 0.5 * E, 0.0)),
            valid=df(np.ones_like(X, bool)), strategy={g: strategy for g in cls.GASES},
            window={"SO2": "FIT0", "CO": "FIT3", "CO2": "FIT3"},
            correlation={("CO", "CO2"): np.full(n, rho)})

    def test_error_correlation(self):
        t = self._table()
        np.testing.assert_allclose(t.error_correlation("CO", "CO2"), -0.7)
        np.testing.assert_allclose(t.error_correlation("CO2", "CO"), -0.7)
        assert not np.any(t.error_correlation("SO2", "CO"))
        # an independent background (σ_b = σ/2) dilutes it: −0.7 / (1 + 1/4)
        t = self._table(strategy="quantile")
        np.testing.assert_allclose(t.error_correlation("CO", "CO2", excess=True), -0.7 / 1.25)

    def test_fitted_background_enters_with_its_correlation(self):
        n = 50
        t = self._table(n=n)
        t = dataclasses.replace(
            t, strategy={**t.strategy, "CO2": "fitted"},
            background_error=t.background_error.assign(CO2=3e19),
            correlation={("CO", "CO2"): np.full(n, 0.2),
                         ("CO2", "CO2" + BACKGROUND_KEY): np.full(n, -0.6),
                         ("CO", "CO2" + BACKGROUND_KEY): np.full(n, 0.1)})
        e, b = 6.25e19, 3e19
        _, s = t.column("CO2", excess=True)
        np.testing.assert_allclose(s, np.sqrt(e ** 2 + b ** 2 + 2 * 0.6 * e * b))
        expect = (0.2 * 1e17 * e - 0.1 * 1e17 * b) / (1e17 * s)
        np.testing.assert_allclose(t.error_correlation("CO", "CO2", excess=True), expect)

    def test_concat_keeps_and_pads(self):
        a = self._table(n=40)
        b = self._table(seed=6, n=30)
        b = dataclasses.replace(b, correlation={}, time=b.time + pd.Timedelta(hours=1))
        both = CompositionTable.concat([a, b])
        r = both.error_correlation("CO", "CO2")
        assert np.sum(r == -0.7) == 40 and np.sum(r == 0) == 30

    def test_ratios_use_it_and_r_overrides(self):
        from plumeIR.regression import york_fit
        t = self._table()
        x, sx = t.column("CO")
        y, sy = t.column("CO2")
        line = series_ratios(t, "CO2", "CO", jackknife_width=None).iloc[0]
        assert line.slope == pytest.approx(york_fit(x, y, sx, sy, -0.7).slope, rel=1e-10)
        zero = series_ratios(t, "CO2", "CO", jackknife_width=None, r=0.0).iloc[0]
        assert zero.slope == pytest.approx(york_fit(x, y, sx, sy).slope, rel=1e-10)
        assert zero.slope != pytest.approx(line.slope, rel=1e-6)
        mr = moving_ratio(t, "CO2", "CO", 5.0)
        assert np.isfinite(mr.table.slope).all()

    def test_components_match_york_with_correlation(self):
        from plumeIR.analysis.components import composition
        t = self._table()
        pr = pooled_ratio(t, "CO2", "CO", 2.0)
        c = composition(t, ["CO", "CO2"], reference="CO", intercept="window", width=2.0,
                        jackknife=False)
        assert c.ratios.ratio["CO2"] == pytest.approx(pr.iloc[0].slope, rel=1e-8)
        assert c.fit.reduced_chi2 == pytest.approx(pr.iloc[0].mswd, rel=1e-8)

    def test_negligible_correlation_is_the_diagonal_fit(self):
        from plumeIR.analysis.components import fit_components
        t = self._table(rho=0.0)
        X = np.column_stack([t.column(g)[0] for g in self.GASES])
        E = np.column_stack([t.column(g)[1] for g in self.GASES])
        C = np.tile(np.eye(3), (len(X), 1, 1))
        C[:, 1, 2] = C[:, 2, 1] = 1e-12
        g = np.arange(len(X)) // 20
        for rank in (1, 2):
            a = fit_components(X, E, rank, groups=g)
            b = fit_components(X, E, rank, groups=g, corr=C)
            assert b.chi2 == pytest.approx(a.chi2, rel=1e-9)
            pa, pb = (f.loadings @ np.linalg.pinv(f.loadings) for f in (a, b))
            np.testing.assert_allclose(pa, pb, atol=1e-8)

    def test_rank_table_and_moving_composition_run(self):
        from plumeIR.analysis.components import moving_composition, rank_table
        t = self._table()
        rk = rank_table(t, intercept="window", width=2.0)
        assert (rk.chi2.diff().dropna() < 0).all()
        assert rk.loc[1, "reduced_chi2"] == pytest.approx(1.0, abs=0.25)
        mc = moving_composition(t, 5.0, jackknife_blocks=0)
        assert np.isfinite(mc.table["CO2"]).mean() > 0.9
