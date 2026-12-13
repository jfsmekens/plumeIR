"""Per-spectrum quantities by name (``plumeIR.quantities``)."""

from __future__ import annotations

import subprocess
import sys
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

from plumeIR.config.objects import FitWindowConfig, LayerGeometry, SolarGeometry
from plumeIR.constants import POSSIBLE_AEROSOLS, POSSIBLE_GASES
from plumeIR.parameters.parameter import Parameter, ParameterKind, ParameterSet
from plumeIR.series.folder import read_quantities
from plumeIR.plotting.coloring import point_colors
from plumeIR.quantities import SPECIES, WORDS, Quantity, QuantityError, QuantityTable
from plumeIR.retrieval.results import _COLUMNS, ResultsTable

N = 6
IDS = [f"2021-08-11T10:00:0{i}" for i in range(N)]
LAYER = LayerGeometry(pathlength=1.0, atm_temp=290.0, atm_pres=1000.0, plume_temp=450.0,
                      plume_pres=1000.0)
SOLAR = SolarGeometry(obs_height=0.5, atm_path=Path("/x.atm"))

#: (window, parameter, kind, target, varied): every case of the naming rule.
ENTRIES = [
    ("FIT0", "SO2", "GAS_PLUME", True, True),
    ("FIT0", "N2O", "GAS_ATM", False, True),
    ("FIT0", "plume_temp", "TEMPERATURE", False, True),     # fitted here, held in FIT1
    ("FIT0", "fov", "SPECTRAL", False, True),
    ("FIT1", "SO2", "GAS_PLUME", False, True),              # an interferer here
    ("FIT1", "HCl", "GAS_PLUME", True, True),
    ("FIT1", "N2O", "GAS_ATM", True, True),
    ("FIT1", "plume_temp", "TEMPERATURE", False, False),
    ("FIT1", "fov", "SPECTRAL", False, True),
    ("FIT1", "atm_temp", "TEMPERATURE", False, True),       # in one window only
    ("FIT1", "CO2", "GAS_PLUME", True, True),               # dual
    ("FIT1", "CO2_atm", "GAS_ATM", False, True),
    ("FIT1", "H2SO4_aq", "AERO_PLUME", True, True),
    ("FIT1", "r0_H2SO4_aq", "AERO_PLUME", True, True),
    ("PATH", "CH4", "GAS_ATM", False, True),
]


def _value(window: str, name: str, i: int) -> float:
    return 1.0 + i + 10.0 * ENTRIES.index(next(e for e in ENTRIES if e[:2] == (window, name)))


def _table(fail: tuple[str, int] | None = None) -> ResultsTable:
    rows = []
    for i, sid in enumerate(IDS):
        for w, name, kind, target, varied in ENTRIES:
            v = _value(w, name, i)
            column = kind in ("GAS_PLUME", "GAS_ATM", "AERO_PLUME") and not name.startswith("r0_")
            rows.append({**dict.fromkeys(_COLUMNS, np.nan),
                         "spectrum_id": sid, "window": w, "parameter": name,
                         "species": name.removeprefix("r0_"), "kind": kind, "varied": varied,
                         "value": v, "error": 0.1 * v,
                         "scd": 1e18 * v if column else np.nan,
                         "scd_error": 1e17 * v if column else np.nan,
                         "xgas_ppm": 0.01 * v if kind == "GAS_ATM" else np.nan,
                         "xgas_ppm_error": 0.001 * v, "is_target": target,
                         "success": (w, i) != fail, "rmse": 0.5, "r2": 0.9 + 0.01 * i})
    return ResultsTable(pd.DataFrame(rows, columns=_COLUMNS))


def _q(geometry=LAYER, **kw) -> QuantityTable:
    return QuantityTable.from_table(_table(**kw), geometry)


class TestNames:

    @pytest.mark.parametrize("name, canonical", [
        ("SO2", "SO2"),                       # target in FIT0, also fitted in FIT1
        ("so2", "SO2"),
        ("fit1_so2", "FIT1_SO2"),
        ("FIT1_atm_temp", "FIT1_atm_temp"),   # underscores in the parameter
        ("atm_temp", "atm_temp"),             # only FIT1 has it
        ("plume_temp", "plume_temp"),         # only FIT0 fits it
        ("gas_temp", "plume_temp"),           # former name
        ("H2SO4", "H2SO4_aq"),
        ("r0_h2so4_aq", "r0_H2SO4_aq"),
        ("path_ch4", "PATH_CH4"),
        ("CO2_atm", "CO2_atm"),
        ("fit0_r2", "FIT0_R2"),
        ("SO2.ERR", "SO2.err"),
        ("plume", "SO2"),
        ("Time", "time"),
        ("species", "species"),
    ])
    def test_canonical(self, name, canonical):
        assert _q().canonical(name) == canonical

    def test_target_is_its_own_window(self):
        v = _q().resolve("SO2", IDS).values
        np.testing.assert_allclose(v, [1e18 * _value("FIT0", "SO2", i) for i in range(N)])
        assert _q().resolve("plume_temp", IDS).window == "FIT0"

    @pytest.mark.parametrize("name, listed", [
        ("fov", "FIT0_fov, FIT1_fov"), ("R2", "FIT0_R2, FIT1_R2, PATH_R2")])
    def test_ambiguous_names_list_the_choices(self, name, listed):
        with pytest.raises(QuantityError, match=listed):
            _q().canonical(name)

    def test_target_in_two_windows_is_ambiguous(self):
        t = _table()
        t.df.loc[t.df["parameter"] == "fov", "is_target"] = True
        with pytest.raises(QuantityError, match="FIT0_fov, FIT1_fov"):
            QuantityTable.from_table(t, LAYER).canonical("fov")
        # declared in one, it is that one's
        t.df.loc[t.df["window"] == "FIT0", "is_target"] = False
        assert QuantityTable.from_table(t, LAYER).resolve("fov", IDS).window == "FIT1"

    @pytest.mark.parametrize("name, match", [
        ("rainbow", "rainbow.*SO2, HCl"), ("FIT9_SO2", "FIT9_SO2"),
        ("FIT0_HCl", "FIT0 has no such parameter"), ("time.err", "no error"),
        ("FIT0_R2.err", "no error"), ("sun_fraction", "solar"), ("XN2O", "not a quantity"),
        ("tracer", "no path tracer")])
    def test_refused(self, name, match):
        with pytest.raises(QuantityError, match=match):
            _q().canonical(name)

    def test_words_are_not_species(self):
        names = {s.lower() for s in (*POSSIBLE_GASES, *POSSIBLE_AEROSOLS)}
        assert not names & {SPECIES, *WORDS, "visible", "none"}

    def test_a_run_about_to_start_knows_the_same_names(self):
        windows, params = {}, {}
        for label, gas in (("FIT0", "SO2"), ("FIT1", "HCl")):
            windows[label] = FitWindowConfig(
                label=label, wn_start=2400.0, wn_stop=2500.0, atm_gases=(), plume_gases=(gas,),
                plume_aero=(), targets=(gas,), polydeg=0)
            params[label] = ParameterSet([
                Parameter(gas, 1.0, True, (0.0, np.inf), ParameterKind.GAS_PLUME, ref_column=1.0),
                Parameter("plume_temp", 450.0, label == "FIT0", (300.0, 1000.0),
                          ParameterKind.TEMPERATURE)])
        q = QuantityTable.for_windows(windows, params, LAYER)
        assert q.canonical("hcl") == "HCl" and q.canonical("FIT1_plume_temp")
        assert q.canonical("plume_temp") == "plume_temp"
        assert q.canonical("reg_lag_mid")                 # measured later
        assert not q.resolve("SO2", IDS).has_values
        with pytest.raises(QuantityError):
            q.canonical("CO")


class TestValues:

    def test_columns_parameters_and_errors(self):
        q = _q()
        np.testing.assert_allclose(q.resolve("FIT1_fov", IDS).values,
                                   [_value("FIT1", "fov", i) for i in range(N)])
        so2 = q.resolve("SO2", IDS)
        np.testing.assert_allclose(q.resolve("SO2.err", IDS).values, so2.errors)
        np.testing.assert_allclose(so2.errors, 0.1 * so2.values)
        assert "molec" in so2.unit and q.resolve("H2SO4_aq", IDS).unit.startswith("g m")
        assert q.resolve("r0_H2SO4_aq", IDS).unit == "µm"

    def test_follow_the_ids_asked_for(self):
        q, whole = _q(), _q().resolve("HCl", IDS).values
        part = q.resolve("HCl", [IDS[4], "unknown", IDS[1]]).values
        np.testing.assert_array_equal(part, [whole[4], np.nan, whole[1]])

    def test_failed_fit_has_no_value_but_its_r2(self):
        q = _q(fail=("FIT0", 2))
        assert np.isnan(q.resolve("SO2", IDS).values[2])
        assert np.isfinite(q.resolve("FIT1_SO2", IDS).values).all()
        assert np.isfinite(q.resolve("FIT0_R2", IDS).values).all()

    def test_one_spectrum_at_a_time_gives_the_same(self):
        whole, live = _q(), QuantityTable("layer")
        for _, rows in _table().df.groupby("spectrum_id", sort=False):
            live.add(rows)
        for w, name, *_ in ENTRIES:
            np.testing.assert_array_equal(live.resolve(f"{w}_{name}", IDS).values,
                                          whole.resolve(f"{w}_{name}", IDS).values)

    def test_labels_name_the_window_unless_a_target(self):
        q = _q()
        assert "FIT" not in q.resolve("HCl", IDS).label
        assert "(FIT1)" in q.resolve("FIT1_SO2", IDS).label
        assert "(FIT1)" in q.resolve("atm_temp", IDS).label
        assert q.resolve("atm_temp", IDS).axis_label.endswith("[K]")
        assert "plume" in q.resolve("CO2", IDS).label
        assert "ambient" in q.resolve("CO2_atm", IDS).label

    def test_time(self):
        t = _q().resolve("time", IDS)
        assert t.is_time and t.values[1] - t.values[0] == np.timedelta64(1, "s")
        assert list(_q().resolve("time", ["a", "b"]).values) == [1.0, 2.0]
        # ids with and without fractions of a second, as real folders mix
        assert _q().resolve("time", [IDS[0], IDS[1] + ".5"]).is_time

    def test_species_is_not_a_quantity(self):
        with pytest.raises(QuantityError, match="colour"):
            _q().resolve("species", IDS)


class TestSolarAndWholeSpectrum:

    def test_xgas(self):
        q = _q(SOLAR)
        x = q.resolve("XN2O", IDS)
        assert x.window == "FIT1" and x.unit == "ppm"        # the target window
        np.testing.assert_allclose(x.values, [0.01 * _value("FIT1", "N2O", i) for i in range(N)])
        assert q.resolve("fit0_xn2o", IDS).name == "FIT0_XN2O"
        assert q.resolve("XCO2", IDS).values[0] == pytest.approx(
            0.01 * _value("FIT1", "CO2_atm", 0))             # a dual gas: the ambient part
        with pytest.raises(QuantityError):
            q.canonical("XHCl")                              # a plume gas has none

    def test_tracer_is_xgas_never_the_column(self):
        assert _q(SOLAR).canonical("tracer") == "XN2O"
        t = _table()
        t.df.loc[t.df["parameter"] == "N2O", "is_target"] = False
        with pytest.raises(QuantityError, match="FIT0_XN2O, FIT1_XN2O"):
            QuantityTable.from_table(t, SOLAR).canonical("tracer")

    def test_delta_xgas(self):
        q = _q(SOLAR)
        assert not q.resolve("dXN2O", IDS).has_values        # not analysed yet
        q.add_xgas(pd.DataFrame({"spectrum_id": IDS, "window": "FIT1", "gas": "N2O",
                                 "delta_ppm": np.arange(N), "delta_ppm_error": 0.1}))
        np.testing.assert_array_equal(q.resolve("dxn2o", IDS).values, np.arange(N))
        q.add_xgas(pd.DataFrame())
        assert not q.resolve("dXN2O", IDS).has_values        # replaced

    def test_sun(self):
        q = _q(SOLAR)
        q.add_observations(pd.DataFrame(
            {"sun_fraction_mir": np.linspace(0.5, 1, N), "sun_fraction_nir": 0.7,
             "airmass_plane": 2.0, "time_utc": "x"}, index=IDS))
        sun = q.resolve("visible", IDS)
        assert sun.name == "sun_fraction" and sun.values.max() == 0.7
        assert q.resolve("airmass", IDS).values[0] == 2.0
        norm = point_colors(sun).norm
        assert (norm.vmin, norm.vmax) == (0.0, 1.0)

    def test_path_tracer(self):
        q = _q()
        q.add_observations(pd.DataFrame({"tracer_path_km": np.arange(N) + 1.0}, index=IDS))
        assert q.canonical("tracer") == "tracer_path"
        assert q.resolve("tracer", IDS).axis_label.endswith("[km]")

    def test_preprocessing(self):
        q = _q()
        q.add_preprocess(pd.DataFrame({"spectrum_id": IDS, "reg_lag_mid": 0.1,
                                       "bkg_flags": "x", "other": 1.0}))
        assert q.resolve("REG_lag_mid", IDS).values[0] == 0.1
        for name in ("bkg_flags", "other"):
            with pytest.raises(QuantityError):
                q.canonical(name)

    def test_results_folder(self, tmp_path):
        table = _table()
        pd.DataFrame({"spectrum_id": IDS, "sun_visible_fraction": 0.8, "sun_elev": 30.0}).to_csv(
            tmp_path / "results_wide.csv", index=False)        # an older folder's name
        (tmp_path / "preprocess.csv").write_text("")           # unreadable: not fatal
        (tmp_path / "analysis").mkdir()
        pd.DataFrame({"spectrum_id": IDS, "window": "FIT1", "gas": "N2O", "delta_ppm": 1.0,
                      "delta_ppm_error": 0.1}).to_csv(tmp_path / "analysis" / "xgas.csv",
                                                      index=False)
        q = read_quantities(SimpleNamespace(
            table=table, config={"geometry": SOLAR}, results_dir=tmp_path))
        for name, value in (("sun_fraction", 0.8), ("sun_elev", 30.0), ("dXN2O", 1.0)):
            np.testing.assert_allclose(q.resolve(name, IDS).values, value)


class TestColors:

    def test_outliers_do_not_set_the_scale(self):
        values = np.r_[np.linspace(1.0, 2.0, 200), 1e6, np.inf, np.nan]
        norm = point_colors(Quantity("N2O", values)).norm
        assert 1.0 <= norm.vmin < norm.vmax < 2.1

    def test_no_values_no_colours(self):
        assert point_colors(Quantity("N2O", np.full(3, np.nan))) is None

    def test_choices_leave_out_what_shows_nothing(self):
        t = _table()
        t.df.loc[t.df["parameter"] == "HCl", "scd"] = 1.0      # constant
        got = QuantityTable.from_table(t, LAYER).color_choices(IDS)
        assert got[:3] == ["time", "plume_temp", "SO2"]
        assert "HCl" not in got and "sun_fraction" not in got and "FIT1_R2" in got
        assert len(set(got)) == len(got)


def test_no_plotting():
    """A GUI's controller or a script can use the names without the plots."""
    code = "import sys, plumeIR.quantities; sys.exit('plumeIR.plotting' in sys.modules)"
    assert subprocess.run([sys.executable, "-c", code]).returncode == 0
