"""
The measurements at the observer: obs_temp, obs_pres, obs_rh, obs_log
(3.0.0rc9, 2026-12-16).

Covers the log (reading, interpolation, its rules), the config (migrations of
atm_temp / atm_pres, *PLOT rh and sounding : surface; the layer H2O
reference from obs_rh; a quantity given both ways), the spectra's readings,
the per-spectrum seeding of the fits and the solar dry-air column.  The
profile adjustment is in test_atmosphere.py.
"""
from __future__ import annotations

import logging
from dataclasses import replace
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

from plumeIR.atmosphere import observer as O
from plumeIR.config.builder import build_from_raw
from plumeIR.config.objects import EmissionGeometry, LayerGeometry
from plumeIR.config.parser import (migrate_observer_keys, migrate_renamed_keys,
                                   read_config)
from plumeIR.exceptions import ConfigError
from plumeIR.parameters.parameter import Parameter, ParameterKind, ParameterSet
from plumeIR.spectra import Spectrum, SpectrumType
from plumeIR.standards import GAS_DEFAULTS
from plumeIR.units import rh_to_vmr

from test_config_keys import _LAYER

T0 = datetime(2021, 8, 11, 9, 0, 0)


def _log(tmp_path: Path, text: str, name: str = "obs.csv") -> Path:
    path = tmp_path / name
    path.write_text(text, encoding="utf-8")
    return path


_GOOD = ("time,Temp,pres,rh\n"
         "2021-08-11 09:00:00,283.0,973.0,60\n"
         "2021-08-11 09:10:00,285.0,972.0,\n"
         "2021-08-11 09:20:00,287.0,971.0,50\n")


def _spectrum(minutes: float, duration_s: float | None = None) -> Spectrum:
    wn = np.linspace(2400.0, 2550.0, 5)
    return Spectrum(x=wn, y=np.ones_like(wn), x_unit="wn",
                    timestamp=T0 + timedelta(minutes=minutes),
                    filename=Path(f"s{minutes:g}.spc"), spec_type=SpectrumType.SBM,
                    duration_s=duration_s)


def _emission(**kw) -> EmissionGeometry:
    return EmissionGeometry(plume_height=1.0, plume_thickness=0.4, elev=25.0,
                            atm_path=Path("mls.atm"), **kw)


def _layer(**kw) -> LayerGeometry:
    return LayerGeometry(pathlength=1.0, **{"plume_temp": 450.0, "plume_pres": 972.0, **kw})


def _layer_ini(tmp_path: Path, geom: str = "", plot: str = "",
               air: str = "obs_temp    : 280\nobs_pres    : 1000\n") -> dict:
    text = _LAYER.format(data_dir=tmp_path, extra_data="", extra_geom=geom,
                         extra_retr="", extra_defaults="", extra_fit="")
    text = text.replace("obs_temp    : 280\nobs_pres    : 1000\n", air)
    if plot:
        text += f"\n*PLOT\n{plot}\n"
    path = tmp_path / "run.ini"
    path.write_text(text, encoding="utf-8")
    return build_from_raw(read_config(path), base_dir=tmp_path)


# =============================================================================
# The log
# =============================================================================

class TestLog:

    def test_read_and_interpolate(self, tmp_path):
        log = O.read_observer_log(_log(tmp_path, _GOOD))
        assert log.quantities == ("temp", "pres", "rh")
        assert len(log.sha256) == 64
        assert log.median("temp") == 285.0
        assert log.median("rh") == 55.0                 # the blank row is skipped
        t = np.array([T0 + timedelta(minutes=5), T0 + timedelta(minutes=15)],
                     dtype="datetime64[ns]")
        np.testing.assert_allclose(log.at("temp", t), [284.0, 286.0])
        np.testing.assert_allclose(log.at("rh", t), [57.5, 52.5])

    def test_outside_the_log_is_an_error(self, tmp_path):
        log = O.read_observer_log(_log(tmp_path, _GOOD))
        t = np.array([T0 + timedelta(minutes=21)], dtype="datetime64[ns]")
        with pytest.raises(O.ObserverError, match="outside"):
            log.at("temp", t)

    @pytest.mark.parametrize("text, match", [
        ("temp,pres\n283,973\n284,972\n", "time"),
        ("time,temp\n2021-08-11T09:00:00+00:00,283\n2021-08-11T09:10:00+00:00,284\n",
         "time zone"),
        ("time,temp\n2021-08-11 09:00,283\n2021-08-11 09:00,284\n", "repeat"),
        ("time,temp\n2021-08-11 09:00,283\n", "two"),
        ("time,rh\n2021-08-11 09:00,50\n2021-08-11 09:10,150\n", "rh"),
        ("time,pres\n2021-08-11 09:00,-1\n2021-08-11 09:10,973\n", "pres"),
        ("time,wind\n2021-08-11 09:00,3\n2021-08-11 09:10,4\n", "temp"),
    ])
    def test_bad_logs(self, tmp_path, text, match):
        with pytest.raises(ConfigError, match=match):
            O.read_observer_log(_log(tmp_path, text, name=f"bad{abs(hash(text))}.csv"))

    def test_other_columns_warned(self, tmp_path, caplog):
        text = "time,temp,wind\n2021-08-11 09:00,283,3\n2021-08-11 09:10,284,4\n"
        with caplog.at_level(logging.WARNING, logger="plumeIR.atmosphere.observer"):
            log = O.read_observer_log(_log(tmp_path, text, name="wind.csv"))
        assert log.quantities == ("temp",) and "wind" in caplog.text

    def test_a_quantity_comes_from_one_place(self, tmp_path):
        path = _log(tmp_path, _GOOD)
        with pytest.raises(ConfigError, match="obs_temp given both"):
            O.resolve_observer({"temp": 284.0}, path)
        values, logged = O.resolve_observer({"temp": None, "pres": None, "rh": None}, path)
        assert logged == ("temp", "pres", "rh") and values["pres"] == 972.0

    def test_unreadable_log_when_reopening(self, tmp_path, caplog):
        with pytest.raises(ConfigError):
            O.resolve_observer({}, tmp_path / "gone.csv")
        with caplog.at_level(logging.WARNING, logger="plumeIR.atmosphere.observer"):
            values, logged = O.resolve_observer({}, tmp_path / "gone.csv",
                                                check_files=False)
        assert logged == () and "cannot be read" in caplog.text


# =============================================================================
# The spectra's readings
# =============================================================================

class TestReadings:

    def test_logged_at_mid_acquisition(self, tmp_path):
        geom = _emission(obs_height=0.2, lat=38.8, obs_log=_log(tmp_path, _GOOD),
                                obs_temp=285.0, obs_pres=972.0, obs_rh=55.0)
        spectra = O.observe([_spectrum(0.0), _spectrum(4.0, duration_s=120.0)], geom)
        r = spectra[1].observer
        assert r.logged == ("temp", "pres", "rh")
        assert r.temp == pytest.approx(284.0)           # 09:05, mid-acquisition
        table = O.readings_table(spectra)
        assert list(table) == ["obs_temp", "obs_pres", "obs_rh"]
        np.testing.assert_allclose(table["obs_temp"], [283.0, 284.0])

    def test_single_values_on_every_spectrum(self):
        geom = _layer(atm_temp=284.0, atm_pres=973.0)
        spectra = O.observe([_spectrum(0.0), _spectrum(1.0)], geom)
        assert all(s.observer.logged == () for s in spectra)
        table = O.readings_table(spectra)
        assert list(table) == ["obs_temp", "obs_pres"]          # no rh given
        assert table["obs_pres"] == [973.0, 973.0]

    def test_nothing_measured_leaves_the_spectra(self):
        spectra = [_spectrum(0.0)]
        out = O.observe(spectra, _emission(obs_height=0.2))
        assert out[0].observer is None

    def test_vmr_ratio(self, tmp_path):
        geom = _emission(obs_height=0.2, lat=38.8, obs_log=_log(tmp_path, _GOOD),
                                obs_temp=285.0, obs_pres=972.0, obs_rh=55.0)
        r = O.observe([_spectrum(0.0)], geom)[0].observer
        expect = (rh_to_vmr(60.0, pres=973.0, temp=283.0)
                  / rh_to_vmr(55.0, pres=972.0, temp=285.0))
        assert O.vmr_ratio(r, O.built_values(geom)) == pytest.approx(expect)
        assert O.vmr_ratio(replace(r, logged=("temp",)), O.built_values(geom)) is None


# =============================================================================
# Config
# =============================================================================

class TestConfig:

    def test_atm_keys_migrate(self, caplog):
        raw = {"GEOMETRY": {"type": "layer", "atm_temp": 284.0, "atm_pres": 973.0}}
        with caplog.at_level(logging.WARNING, logger="plumeIR.config.parser"):
            out = migrate_renamed_keys(raw)
        assert out["GEOMETRY"] == {"type": "layer", "obs_temp": 284.0, "obs_pres": 973.0}
        assert "atm_temp" in caplog.text and "obs_temp" in caplog.text

    def test_both_names_obs_wins_and_both_values_shown(self, caplog):
        raw = {"GEOMETRY": {"atm_temp": 280.0, "obs_temp": 284.0}}
        with caplog.at_level(logging.WARNING, logger="plumeIR.config.parser"):
            out = migrate_renamed_keys(raw)
        assert out["GEOMETRY"] == {"obs_temp": 284.0}
        assert "280" in caplog.text and "284" in caplog.text

    def test_plot_rh_and_sounding_surface_migrate(self, caplog):
        raw = {"GEOMETRY": {"sounding": "Surface"}, "PLOT": {"rh": 60.0, "ratios": None}}
        with caplog.at_level(logging.WARNING, logger="plumeIR.config.parser"):
            out = migrate_observer_keys(raw)
        assert out["GEOMETRY"] == {"sounding": None, "obs_rh": 60.0}
        assert "rh" not in out["PLOT"]
        assert "surface" in caplog.text and "PLOT" in caplog.text

    def test_old_layer_config_builds_the_same(self, tmp_path):
        new = _layer_ini(tmp_path)
        old = _layer_ini(tmp_path, air="atm_temp    : 280\natm_pres    : 1000\n")
        assert old["geometry"] == new["geometry"]
        assert new["geometry"].atm_temp == 280.0 and new["geometry"].atm_pres == 1000.0
        assert new["geometry"].plume_pres == 1000.0         # the template sets it

    def test_layer_requires_temperature_and_pressure(self, tmp_path):
        with pytest.raises(ConfigError, match="GEOMETRY.obs_pres: required"):
            _layer_ini(tmp_path, air="obs_temp    : 280\n")

    def test_plume_pres_defaults_to_obs_pres(self, tmp_path):
        g = _layer_ini(tmp_path, air="obs_temp : 280\nobs_pres : 990\n")["geometry"]
        assert g.atm_pres == 990.0

    def test_obs_rh_sets_the_h2o_reference(self, tmp_path):
        base = _layer_ini(tmp_path)
        wet = _layer_ini(tmp_path, geom="obs_rh : 50")
        vmr = rh_to_vmr(50.0, pres=1000.0, temp=280.0)
        h2o_base = base["params"][0]["H2O"].ref_column
        h2o_wet = wet["params"][0]["H2O"].ref_column
        assert h2o_wet / h2o_base == pytest.approx(vmr / GAS_DEFAULTS["H2O"]["conc"],
                                                   rel=1e-9)
        assert wet["params"][0]["SO2"].ref_column == base["params"][0]["SO2"].ref_column

    def test_h2o_conc_wins_over_obs_rh(self, tmp_path):
        text_defaults = "H2O_conc : 12000"
        a = _layer_ini(tmp_path, geom="obs_rh : 50")
        path = tmp_path / "run.ini"
        path.write_text(path.read_text().replace("*DEFAULTS\n", f"*DEFAULTS\n{text_defaults}\n"))
        b = build_from_raw(read_config(path), base_dir=tmp_path)
        c = _layer_ini(tmp_path)
        path.write_text(path.read_text().replace("*DEFAULTS\n", f"*DEFAULTS\n{text_defaults}\n"))
        d = build_from_raw(read_config(path), base_dir=tmp_path)
        assert b["params"][0]["H2O"].ref_column == d["params"][0]["H2O"].ref_column
        assert a["params"][0]["H2O"].ref_column != b["params"][0]["H2O"].ref_column

    def test_layer_from_a_log(self, tmp_path):
        path = _log(tmp_path, _GOOD)
        g = _layer_ini(tmp_path, air=f"obs_log : {path}\n")["geometry"]
        assert (g.atm_temp, g.atm_pres, g.obs_rh) == (285.0, 972.0, 55.0)
        assert g.obs_log == path

    def test_layer_log_adds_a_held_atm_temp(self, tmp_path):
        """With obs_log every layer window carries atm_temp, held unless fitted,
        so the per-spectrum reading reaches the forward model; without a log
        a held atm_temp is the geometry's and the parameter set is unchanged."""
        path = _log(tmp_path, _GOOD)
        logged = _layer_ini(tmp_path, air=f"obs_log : {path}\n")["params"]
        assert all(p["atm_temp"].vary is False and p["atm_temp"].value == 285.0
                   for p in logged)
        assert all("atm_temp" not in p.names() for p in _layer_ini(tmp_path)["params"])

    def test_layer_log_without_temperature(self, tmp_path):
        path = _log(tmp_path, "time,pres\n2021-08-11 09:00,973\n2021-08-11 09:10,972\n",
                    name="p.csv")
        with pytest.raises(ConfigError, match="temp"):
            _layer_ini(tmp_path, air=f"obs_log : {path}\n")


# =============================================================================
# Per spectrum
# =============================================================================

def _params(*names_values: tuple[str, float, bool, tuple]) -> ParameterSet:
    return ParameterSet([Parameter(name=n, value=v, vary=vary, bounds=b,
                                   kind=ParameterKind.TEMPERATURE)
                         for n, v, vary, b in names_values])


class TestSeeding:

    def _logged(self, tmp_path, geom):
        return O.observe([_spectrum(5.0)], geom)[0]

    def test_layer_atm_temp_from_the_log(self, tmp_path):
        from plumeIR.retrieval.run import _logged_observer
        geom = _layer(atm_temp=285.0, atm_pres=972.0,
                             obs_log=_log(tmp_path, _GOOD))
        s = self._logged(tmp_path, geom)
        base = _params(("atm_temp", 285.0, False, (250.0, 350.0)))
        out = _logged_observer(base, s, geom, "s5")
        assert out["atm_temp"].value == pytest.approx(284.0)
        assert out["atm_temp"].vary is False

    def test_single_values_change_nothing(self):
        from plumeIR.retrieval.run import _logged_observer
        geom = _layer(atm_temp=285.0, atm_pres=972.0)
        s = O.observe([_spectrum(5.0)], geom)[0]
        base = _params(("atm_temp", 285.0, False, (250.0, 350.0)))
        assert _logged_observer(base, s, geom, "s5") is base

    def test_emission_dt_prox_and_h2o(self, tmp_path):
        from plumeIR.retrieval.run import _logged_observer
        geom = _emission(obs_height=0.2, lat=38.8, obs_log=_log(tmp_path, _GOOD),
                                obs_temp=285.0, obs_pres=972.0, obs_rh=55.0)
        s = self._logged(tmp_path, geom)
        base = _params(("dt_prox", 0.0, True, (-20.0, 20.0)),
                       ("H2O_sc", 1.0, True, (0.1, 3.0)))
        out = _logged_observer(base, s, geom, "s5")
        assert out["dt_prox"].value == pytest.approx(-1.0)
        assert out["H2O_sc"].value == pytest.approx(O.vmr_ratio(s.observer,
                                                                O.built_values(geom)))

    def test_clipped_to_bounds(self, tmp_path, caplog):
        from plumeIR.retrieval.run import _logged_observer
        geom = _layer(atm_temp=285.0, atm_pres=972.0,
                             obs_log=_log(tmp_path, _GOOD))
        s = self._logged(tmp_path, geom)
        base = _params(("atm_temp", 285.0, False, (284.5, 350.0)))
        with caplog.at_level(logging.WARNING, logger="plumeIR.retrieval.run"):
            out = _logged_observer(base, s, geom, "s5")
        assert out["atm_temp"].value == 284.5 and "atm_temp" in caplog.text


def test_solar_dry_air_per_spectrum():
    from plumeIR.atmosphere.column import DryAirColumn
    base = DryAirColumn(p_obs=1000.0, p_source="obs_pres", g_mean=9.8,
                        air_column=2.0e25, h2o_prior=4.0e22, profile_dry=1.99e25)
    per = base.with_pressures({"a": 990.0})
    assert per.for_spectrum("b") is per
    a = per.for_spectrum("a")
    assert a.air_column == pytest.approx(2.0e25 * 0.99)
    assert a.p_obs == 990.0 and a.p_source == "obs_log"
