"""
Tests for ``plumeIR plot`` (``plumeIR.cli.plot``), the figures it draws
(``plumeIR.plotting.quantity_plots``) and the selection of spectra
(``plumeIR.selection``).

Validated first (2026-12-08) on a solar, a layer and an emission results folder:
the York lines equal those of the ratio panels and the analysis (layer HCl/SO2
0.03761 ± 0.00055, H2SO4_aq/SO2 0.01244).
"""

from __future__ import annotations

from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

import plumeIR.cli.main as cli
import plumeIR.cli.plot as plot_cli
from plumeIR.config.objects import LayerGeometry, SolarGeometry
from plumeIR.exceptions import PlumeIRError
from plumeIR.plotting.coloring import point_colors
from plumeIR.plotting.scatter import plot_scatter
from plumeIR.plotting.quantity_plots import PlotOptions, fit_line, same_units
from plumeIR.plotting.series import default_series, panel_limits, plot_series, series_panels
from plumeIR.quantities import Quantity, QuantityError, QuantityTable
from plumeIR.retrieval.results import _COLUMNS, ResultsTable
from plumeIR.selection import Condition, SelectionError, find_spectrum, select_spectra
from plumeIR.units import molec_cm2_to_g_m2

N = 40
IDS = [str(t.isoformat()) for t in pd.date_range("2021-08-12T09:58", periods=N, freq="10s")]
LAYER = LayerGeometry(pathlength=1.0, atm_temp=290.0, atm_pres=1000.0, plume_temp=450.0,
                      plume_pres=1000.0)
SOLAR = SolarGeometry(obs_height=0.5, atm_path=Path("/x.atm"))
SO2 = 1e18 * (2 + np.sin(np.arange(N)))
R2 = np.linspace(0.8, 0.99, N)


def _table() -> ResultsTable:
    """SO2, HCl = 0.04 SO2, an aerosol, and ``fov`` in two windows."""
    entries = [("FIT0", "SO2", "GAS_PLUME", True, SO2), ("FIT1", "HCl", "GAS_PLUME", True, 0.04 * SO2),
               ("FIT1", "ASH", "AERO_PLUME", True, SO2 / 1e19),
               ("FIT0", "fov", "SPECTRAL", False, 0.04 + R2 / 100),
               ("FIT1", "fov", "SPECTRAL", False, 0.05 + R2 / 100),
               ("FIT1", "plume_temp", "TEMPERATURE", True, np.full(N, 450.0))]
    rows = []
    for i, sid in enumerate(IDS):
        for w, name, kind, target, v in entries:
            rows.append({**dict.fromkeys(_COLUMNS, np.nan), "spectrum_id": sid, "window": w,
                         "parameter": name, "species": name, "kind": kind,
                         "varied": name != "plume_temp", "value": v[i], "error": 0.01 * v[i],
                         "scd": v[i], "scd_error": 0.01 * v[i], "is_target": target,
                         "success": (name, i) != ("SO2", 5), "rmse": 1.0, "r2": R2[i]})
    return ResultsTable(pd.DataFrame(rows, columns=_COLUMNS))


@pytest.fixture()
def q() -> QuantityTable:
    return QuantityTable.from_table(_table(), LAYER)


@pytest.fixture()
def folder(tmp_path, monkeypatch) -> Path:
    """A results folder: only its tables are read here."""
    run = tmp_path / "run"
    run.mkdir()
    monkeypatch.setattr(plot_cli, "read_results_folder", lambda d, require_fits=True: SimpleNamespace(
        table=_table(), fits=None, config={"geometry": LAYER}, results_dir=Path(d)))
    return run


class TestSelection:

    @pytest.mark.parametrize("text, expected", [
        ("FIT2_R2>0.9", ("FIT2_R2", ">", 0.9)), (" SO2 <= 1e18 ", ("SO2", "<=", 1e18)),
        ("shift<-0.5", ("shift", "<", -0.5)), ("SO2.err>=2", ("SO2.err", ">=", 2.0))])
    def test_conditions(self, text, expected):
        c = Condition.parse(text)
        assert (c.name, c.op, c.value) == expected

    @pytest.mark.parametrize("text", ["SO2", "SO2=1", "SO2>", ">1", "SO2>x", "1<SO2<2",
                                      "SO2>nan", "SO2>>1", "SO2>__import__('os')"])
    def test_bad_conditions(self, text):
        with pytest.raises(SelectionError, match="expected NAME<VALUE"):
            Condition.parse(text)

    def test_all_must_hold_and_a_failed_fit_meets_none(self, q):
        s = select_spectra(q, IDS, ["so2>0", "FIT0_R2>=0.85"])
        np.testing.assert_array_equal(s.keep, (R2 >= 0.85) & (np.arange(N) != 5))
        assert s.describe() == f"{s.keep.sum()} of {N} spectra: SO2 > 0, FIT0_R2 >= 0.85"
        assert not select_spectra(q, IDS, ["SO2<1e30"]).keep[5]
        assert select_spectra(q, IDS).describe() == f"{N} spectra"

    @pytest.mark.parametrize("start, stop, n", [
        ("10:00", None, 28), (None, "10:00", 13), ("10:00", "10:01:00", 7),
        ("9:59", "09:59", 1), ("2021-08-12T10:00", None, 28), (None, "2021-08-12", N),
        ("2021-08-12", None, N)])
    def test_times_include_both_ends(self, q, start, stop, n):
        assert select_spectra(q, IDS, start=start, stop=stop).keep.sum() == n

    def test_a_clock_time_needs_one_day(self, q):
        ids = ["2021-08-12T23:59:00", "2021-08-13T00:01:00"]
        with pytest.raises(SelectionError, match="2021-08-12T10:00"):
            select_spectra(q, ids, start="10:00")

    @pytest.mark.parametrize("kw, match", [
        ({"start": "noon"}, "expected HH:MM"), ({"start": "25:00"}, "expected HH:MM"),
        ({"stop": "2021-08-12T10:00+00:00"}, "without a zone"),
        ({"where": ["FIT0_R2>2"]}, "no spectrum meets FIT0_R2 > 2"),
        ({"start": "11:00"}, "no spectrum")])
    def test_refused(self, q, kw, match):
        with pytest.raises(SelectionError, match=match):
            select_spectra(q, IDS, **kw)

    def test_names_are_checked(self, q):
        for cond in ("fov>1", "time>1", "species>1", "CO>1"):
            with pytest.raises(QuantityError):
                select_spectra(q, IDS, [cond])

    def test_no_times(self, q):
        with pytest.raises(SelectionError, match="no times"):
            select_spectra(q, ["a", "b"], start="10:00")


def test_find_spectrum_by_id_number_or_time():
    assert find_spectrum(IDS, IDS[7]) == 7
    assert find_spectrum(IDS, "1") == 0 and find_spectrum(IDS, "-1") == N - 1
    assert find_spectrum(IDS, str(N)) == N - 1
    assert find_spectrum(IDS, "09:58:44") == 4            # nearest: 09:58:40
    assert find_spectrum(IDS, "2021-08-12T09:58:46") == 5
    for bad in ("0", str(N + 1), f"-{N + 1}", "noon"):
        with pytest.raises(SelectionError):
            find_spectrum(IDS, bad)
    with pytest.raises(SelectionError, match="not an id"):
        find_spectrum(["a", "b"], "c")


class TestQuantities:

    def test_every_window_of_an_ambiguous_name(self, q):
        assert [x.name for x in q.resolve_all("fov", IDS)] == ["FIT0_fov", "FIT1_fov"]
        assert [x.name for x in q.resolve_all("fov.err", IDS)] == ["FIT0_fov.err", "FIT1_fov.err"]
        assert [x.name for x in q.resolve_all("SO2", IDS)] == ["SO2"]
        with pytest.raises(QuantityError):
            q.resolve_all("CO", IDS)

    def test_species_of_columns_only(self, q):
        assert q.resolve("FIT0_SO2", IDS).species == "SO2"
        assert q.resolve("ASH", IDS).is_mass_column
        for name in ("FIT0_fov", "SO2.err", "FIT0_R2", "time"):
            assert q.resolve(name, IDS).species is None

    def test_catalogue_names_resolve_to_themselves(self, q):
        cat = q.catalogue(IDS)
        names = [x.name for x in cat]
        assert {"SO2", "HCl", "FIT0_fov", "FIT1_R2", "plume_temp"} <= set(names)
        assert len(set(names)) == len(names)
        for x in cat:
            np.testing.assert_array_equal(q.resolve(x.name, IDS).values, x.values)

    def test_utc(self, q):
        assert q.utc_times(IDS) is None
        utc = [f"{s}+00:00" for s in IDS]
        q.add_observations(pd.DataFrame({"time_utc": utc}, index=IDS))
        np.testing.assert_array_equal(q.utc_times(IDS), np.array(IDS, dtype="datetime64[ns]"))
        assert q.utc_times([*IDS, "another"]) is None


class TestScatter:

    def test_line(self, q):
        x, y = q.resolve("SO2", IDS), q.resolve("HCl", IDS)
        fit = fit_line(x, y)
        assert fit.method == "odr" and fit.slope == pytest.approx(0.04)
        assert fit.n == N - 1                        # the failed fit left out
        assert fit_line(x, y, "none") is None
        assert fit_line(q.resolve("FIT0_fov", IDS), y) is None      # not two species
        assert fit_line(q.resolve("FIT0_fov", IDS), y, "siegel").method == "siegel"

    def test_a_gas_beside_an_aerosol_is_a_mass(self, q):
        x, y = same_units(q.resolve("SO2", IDS), q.resolve("ASH", IDS))
        np.testing.assert_allclose(x.values[0], molec_cm2_to_g_m2(SO2[0], "SO2"))
        assert x.unit == y.unit and x.is_mass_column
        same = same_units(q.resolve("SO2", IDS), q.resolve("HCl", IDS))
        assert not any(v.is_mass_column for v in same)

    def test_the_line_does_not_set_the_limits(self, q):
        x, y = q.resolve("SO2", IDS), q.resolve("HCl", IDS)
        fit = SimpleNamespace(slope=10.0, intercept=0.0, slope_err=1.0, n=3, method="siegel",
                              mswd=np.nan)
        _, ax = plot_scatter(x, y, fit=fit)
        assert ax.get_ylim()[1] < 1.2 * np.nanmax(y.values)

    def test_no_common_spectrum(self, q):
        x = q.resolve("SO2", IDS)
        with pytest.raises(PlumeIRError, match="no spectrum"):
            plot_scatter(x, Quantity("a", np.full(N, np.nan)))
        with pytest.raises(PlumeIRError, match="time"):
            plot_scatter(q.resolve("time", IDS), x)

    def test_color_range(self):
        v = Quantity("a", np.arange(5.0))
        c = point_colors(v, (1.0, 3.0))
        assert (c.norm.vmin, c.norm.vmax, c.extend) == (1.0, 3.0, "both")
        with pytest.raises(PlumeIRError):
            point_colors(v, (3.0, 1.0))


class TestSeries:

    def test_default_panels(self, q):
        # plume_temp is a target but held
        assert default_series(q, IDS) == ["SO2", "HCl", "ASH", "R2"]
        fig, axes = plot_series(q, ids=IDS)
        assert len(axes) == 4 and axes[-1].get_xlabel() == "Time (instrument clock)"

    def test_a_name_in_two_windows_is_one_panel(self, q):
        assert [len(p) for p in series_panels(q, IDS, ["SO2", "fov"])] == [1, 2]
        _, axes = plot_series(q, ["fov"], ids=IDS)
        assert [t.get_text() for t in axes[0].get_legend().get_texts()] == ["FIT0", "FIT1"]

    def test_overlay_needs_one_unit(self, q):
        assert [len(p) for p in series_panels(q, IDS, ["SO2", "HCl"], True)] == [2]
        for names in (["SO2", "ASH"], ["SO2", "fov"]):
            with pytest.raises(QuantityError, match="one unit"):
                series_panels(q, IDS, names, True)
        with pytest.raises(QuantityError, match="time"):
            series_panels(q, IDS, ["time"])

    def test_outliers_do_not_set_the_limits(self):
        v = np.r_[np.linspace(1, 2, 300), 50.0, np.nan]
        lo, hi = panel_limits(v)
        assert lo < 1.0 and 2.0 < hi < 3.0
        assert panel_limits(np.linspace(1, 2, 300)) is None
        assert panel_limits(np.full(4, 3.0)) is None and panel_limits(np.full(4, np.nan)) is None

    def test_spectra_out_of_order_keep_their_colours(self, q):
        order = np.random.default_rng(0).permutation(N)
        ids = [IDS[i] for i in order]
        keep = order != 3
        c = point_colors(q.resolve("FIT0_R2", [i for i, k in zip(ids, keep) if k]))
        _, (ax,) = plot_series(q, ["HCl"], ids=ids, errors=False, keep=keep, colors=c)
        sc = ax.collections[0]
        np.testing.assert_allclose(sc.get_offsets()[:, 1], np.delete(0.04 * SO2, 3))
        np.testing.assert_allclose(sc.get_facecolors(), c.rgba[np.argsort(
            [i for i, k in zip(ids, keep) if k])])

    def test_axes_given_must_match_the_panels(self, q):
        from matplotlib.figure import Figure
        axes = Figure().subplots(2, 1)
        fig, drawn = plot_series(q, ["SO2", "HCl"], axes, ids=IDS)
        assert drawn == list(axes) and fig is axes[0].figure
        with pytest.raises(PlumeIRError, match="3 axes given"):
            plot_series(q, ["SO2", "HCl"], Figure().subplots(3, 1), ids=IDS)

    def test_quantity_table_needs_ids(self, q):
        with pytest.raises(PlumeIRError, match="needs ids"):
            plot_series(q, ["SO2"])

    def test_scaled_needs_series_results(self, q):
        with pytest.raises(PlumeIRError, match="SeriesResults"):
            plot_series(q, ["SO2"], ids=IDS, scaled=True)

    @staticmethod
    def _join_line(ax):
        from plumeIR.plotting.series import JOIN_WIDTH
        found = [l for l in ax.lines if l.get_linewidth() == JOIN_WIDTH]
        return found[0] if found else None

    def test_join_is_on_by_default(self, q):
        """On since 2026-12-11 (developer), once it broke at every hole."""
        _, (ax,) = plot_series(q, ["HCl"], ids=IDS)
        assert self._join_line(ax) is not None
        _, (ax,) = plot_series(q, ["HCl"], ids=IDS, join=False)
        assert self._join_line(ax) is None

    def test_join_breaks_where_a_spectrum_is_dropped(self, q):
        """Never joins two spectra that are not consecutive (developer, 2026-12-11)."""
        keep = np.ones(N, bool)
        keep[[10, 11]] = False
        _, (ax,) = plot_series(q, ["HCl"], ids=IDS, keep=keep, join=True)
        y = self._join_line(ax).get_ydata()
        assert len(y) == keep.sum() + 1 and np.flatnonzero(np.isnan(y)).tolist() == [10]
        np.testing.assert_allclose(np.delete(y, 10), 0.04 * SO2[keep])

    def test_join_breaks_at_a_failed_fit_and_is_lighter(self, q):
        from matplotlib.colors import to_rgb
        from plumeIR.constants import PLOT_COLORS
        _, (ax,) = plot_series(q, ["SO2"], ids=IDS, join=True)
        line = self._join_line(ax)
        assert np.flatnonzero(np.isnan(line.get_ydata())).tolist() == [5]
        assert np.all(np.array(to_rgb(line.get_color())) >= np.array(to_rgb(PLOT_COLORS["SO2"])))
        assert line.get_zorder() < 2          # beneath the points and bars

    def test_utc_unknown(self, q):
        with pytest.raises(QuantityError, match="UTC"):
            plot_series(q, ["SO2"], ids=IDS, utc=True)

    def test_numbers_without_times(self):
        t = _table()
        t.df["spectrum_id"] = t.df["spectrum_id"].map({s: f"s{i}" for i, s in enumerate(IDS)})
        _, axes = plot_series(QuantityTable.from_table(t, LAYER), ["SO2"],
                              ids=[f"s{i}" for i in range(N)])
        assert axes[-1].get_xlabel() == "Spectrum number"


class TestCommand:

    def test_list(self, folder, capsys):
        assert cli.main(["plot", str(folder), "list"]) == 0
        out = capsys.readouterr().out
        assert "molec cm-2" in out and "FIT0_fov" in out
        assert any(line.startswith("plume_temp") and line.endswith("held")
                   for line in out.splitlines())
        assert not (folder / "plots").exists()

    def test_ratio(self, folder, capsys, tmp_path):
        assert cli.main(["plot", str(folder), "ratio", "hcl:so2", "FIT0_fov:FIT1_fov",
                         "--color-by", "fit0_r2", "--color-range", "0.8", "0.9",
                         "--where", "FIT0_R2>0.85", "--errors", "--csv"]) == 0
        files = sorted(p.name for p in (folder / "plots").iterdir())
        assert files == [f"scatter_{n}_by_FIT0_R2.{e}" for n in ("FIT0_fov_FIT1_fov", "HCl_SO2")
                         for e in ("csv", "png")]
        out = capsys.readouterr().out
        assert "HCl/SO2 = 0.04" in out and "of 40 spectra" in out and "quick look" not in out
        t = pd.read_csv(folder / "plots" / "scatter_HCl_SO2_by_FIT0_R2.csv")
        assert list(t) == ["spectrum_id", "SO2", "SO2.err", "HCl", "HCl.err", "FIT0_R2"]
        assert (t["FIT0_R2"] > 0.85).all() and len(t) == (R2 > 0.85).sum()

    def test_series(self, folder, tmp_path):
        out = tmp_path / "elsewhere"
        assert cli.main(["plot", str(folder), "series", "--output-dir", str(out)]) == 0
        assert cli.main(["plot", str(folder), "series", "SO2", "fov", "--format", "pdf", "--csv",
                         "--no-errors", "--from", "10:00", "--output-dir", str(out)]) == 0
        assert sorted(p.name for p in out.iterdir()) == ["series.png", "series_SO2_fov.csv",
                                                         "series_SO2_fov.pdf"]
        assert list(pd.read_csv(out / "series_SO2_fov.csv"))[3:] == [
            "FIT0_fov", "FIT0_fov.err", "FIT1_fov", "FIT1_fov.err"]
        assert cli.main(["plot", str(folder), "series", "SO2", "--no-join",
                         "--output-dir", str(out)]) == 0
        assert (out / "series_SO2_points.png").exists()

    @pytest.mark.parametrize("argv", [
        ["ratio", "SO2"], ["ratio", "a:b"], ["ratio", "HCl:SO2:CO"], ["ratio", "fov:SO2"],
        ["ratio", "HCl:SO2", "--color-by", "rainbow"], ["ratio", "time:SO2"],
        ["ratio", "HCl:SO2", "--color-range", "0", "1"], ["series", "species"],
        ["series", "SO2", "--where", "x"], ["series", "SO2", "ASH", "--overlay"]])
    def test_errors_write_nothing(self, folder, argv):
        assert cli.main(["plot", str(folder), *argv]) == 1
        assert not (folder / "plots").exists()

    def test_not_a_results_folder(self, tmp_path):
        assert cli.main(["plot", str(tmp_path), "list"]) == 1

    def test_errors_are_correlated_within_a_window(self):
        fits = SimpleNamespace(spectrum_ids=IDS[::-1],
                               correlation=lambda w, a, b: np.linspace(0, 0.5, N))
        s = object.__new__(plot_cli._Series)
        s.stored, s.ids = SimpleNamespace(fits=fits), IDS
        a, b = Quantity("SO2", np.ones(N), window="FIT0"), Quantity("FIT0_CO", np.ones(N), window="FIT0")
        np.testing.assert_allclose(s.correlation(a, b), np.linspace(0.5, 0, N))
        assert s.correlation(a, Quantity("HCl", np.ones(N), window="FIT1")) == 0.0
