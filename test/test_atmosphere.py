"""
Profiles adjusted to the day: sounding readers, hydrostatics, the two
builders, the sounding search (no network) and the run wiring
(plumeIR.atmosphere).
"""

from __future__ import annotations

import json
import logging
from dataclasses import replace
from datetime import datetime, timedelta, timezone
from pathlib import Path

import numpy as np
import pytest

from plumeIR.atmosphere import ProfileRecord, prepare_profile, series_time
from plumeIR.atmosphere import fetch as F
from plumeIR.atmosphere import profile as P
from plumeIR.atmosphere.sounding import (
    EPSILON, Sounding, SoundingError, h2o_ppmv, read_sounding,
    saturation_vapour_pressure,
)

UTC = timezone.utc


# =============================================================================
# Fixtures: a small climatology and soundings written to disk
# =============================================================================

def _clim() -> dict:
    """An isothermal-stratosphere climatology, 0-60 km, hydrostatic."""
    z = np.concatenate([np.arange(0.0, 25.0, 1.0), np.arange(25.0, 61.0, 5.0)])
    t = np.where(z < 11.0, 288.0 - 6.5 * z, 216.5)
    t = np.where(z > 20.0, 216.5 + 1.0 * (z - 20.0), t)
    h2o = np.maximum(10000.0 * np.exp(-z / 2.0), 4.0)
    p = np.empty_like(z)
    p[0] = 1013.0
    for i in range(1, z.size):
        tm = 0.5 * (t[i] + t[i - 1])
        p[i] = p[i - 1] * np.exp(-P.M_DRY * 9.80 * (z[i] - z[i - 1]) * 1e3 / (P.R_GAS * tm))
    zr = P.hypsometric_heights(p, t, h2o, 45.0, 0, 0.0)
    return {"header": ["! test climatology"], "HGT": zr, "PRE": p, "TEM": t,
            "H2O": h2o, "CO2": np.full(z.size, 410.0), "O3": np.full(z.size, 0.1)}


def _csv(path: Path, rows: list[tuple]) -> Path:
    head = ("time,longitude,latitude,pressure_hPa,geopotential height_m,temperature_C,"
            "dew point temperature_C,ice point temperature_C,relative humidity_%,"
            "humidity wrt ice_%,mixing ratio_g/kg,wind direction_degree,wind speed_m/s")
    lines = [head]
    for p, h, t, td, w in rows:
        cell = lambda v, f: (f.format(v) if v is not None else "")
        lines.append(f"2021-08-12 11:02:00,,,{p:.1f},{cell(h, '{:.0f}')},{t:.1f},"
                     f"{cell(td, '{:.1f}')},,,,{cell(w, '{:.2f}')},,")
    path.write_text("\n".join(lines) + "\n")
    return path


def _text(path: Path, rows: list[tuple]) -> Path:
    """Wyoming text list, 7-character columns, blanks for missing values."""
    names = ["PRES", "HGHT", "TEMP", "DWPT", "RELH", "MIXR"]
    out = ["16429 LICT Trapani Observations at 12Z 11 Sep 2019", "",
           "-" * 77, "".join(f"{n:>7s}" for n in names),
           "".join(f"{u:>7s}" for u in ["hPa", "m", "C", "C", "%", "g/kg"]), "-" * 77]
    for r in rows:
        out.append("".join(" " * 7 if v is None else f"{v:7.1f}" for v in r))
    out += ["Station information and sounding indices",
            "                         Station identifier: LICT",
            "                             Station number: 16429",
            "                           Observation time: 190911/1200",
            "                           Station latitude: 37.91",
            "                          Station longitude: 12.50",
            "                          Station elevation: 14.0"]
    path.write_text("\n".join(out) + "\n")
    return path


def _sounding_from_clim(clim: dict, lat: float, top: float = 16.0) -> Sounding:
    """The climatology itself as a sounding, heights as geopotential."""
    keep = clim["HGT"] <= top
    z_m = clim["HGT"][keep] * 1e3
    g_s = float(P.normal_gravity(lat, 0.0))
    x = z_m / P.R_EARTH
    h_gp = g_s * z_m / (1 + x) / P.G0           # inverse of geometric_height
    return Sounding(pres=clim["PRE"][keep], temp=clim["TEM"][keep],
                    h2o=clim["H2O"][keep], hgt_gp=h_gp, source="synthetic")


# =============================================================================
# Readers
# =============================================================================

class TestReaders:

    def test_csv_blank_cells_and_units(self, tmp_path):
        f = _csv(tmp_path / "s.csv", [(1004.0, None, 13.2, 10.2, 7.80),
                                      (1000.0, 73, 12.2, 9.8, 7.62),
                                      (850.0, 1414, 5.0, None, 5.24),
                                      (500.0, 5600, -20.0, None, None)])
        s = read_sounding(f)
        assert s.n_levels == 4
        assert np.isnan(s.hgt_gp[0]) and s.hgt_gp[1] == 73
        np.testing.assert_allclose(s.temp[:2], [286.35, 285.35])
        # dew point where given; the mixing ratio otherwise; NaN when neither
        assert s.h2o[0] == pytest.approx(saturation_vapour_pressure(10.2) / 1004.0 * 1e6)
        w = 5.24e-3
        assert s.h2o[2] == pytest.approx(w / (w + EPSILON) * 1e6)
        assert np.isnan(s.h2o[3])
        assert s.time == datetime(2021, 8, 12, 11, 2, tzinfo=UTC)

    def test_text_fixed_width_with_blanks(self, tmp_path):
        f = _text(tmp_path / "s.txt", [(1017.0, 14.0, 28.2, 17.2, 51.0, 12.28),
                                       (1000.0, 151.0, 24.2, None, 65.0, 12.50),
                                       (850.0, 1500.0, 15.0, 5.0, None, None),
                                       (840.0, 1600.0, None, None, None, None)])
        s = read_sounding(f)
        assert s.n_levels == 3                         # the row without T dropped
        assert s.station == "16429" and s.elevation == 14.0 and s.lat == 37.91
        assert s.time == datetime(2019, 9, 11, 12, 0, tzinfo=UTC)
        w = 12.50e-3
        assert s.h2o[1] == pytest.approx(w / (w + EPSILON) * 1e6)   # no dew point

    def test_dew_point_agrees_with_the_mixing_ratio(self):
        # Wyoming's MIXR from its own dew point: 7.80 g/kg at Td 10.2 °C, 1004 hPa
        x = h2o_ppmv(np.array([1004.0]), np.array([10.2]), np.array([np.nan]))[0] * 1e-6
        assert x / (1 - x) * EPSILON * 1e3 == pytest.approx(7.80, rel=0.005)

    def test_unknown_format_raises(self, tmp_path):
        f = tmp_path / "x.txt"
        f.write_text("nothing to see\n1 2 3\n")
        with pytest.raises(SoundingError, match="not a sounding"):
            read_sounding(f)


# =============================================================================
# Hydrostatics
# =============================================================================

class TestHydrostatics:

    def test_isothermal_scale_height(self):
        # Dry isothermal air, 0-2 km: dz = R T/(M g) ln(p0/p) with g ~ const.
        p = np.array([1000.0, 900.0, 800.0])
        z = P.hypsometric_heights(p, np.full(3, 250.0), np.zeros(3), 45.0, 0, 0.0)
        g = float(P.normal_gravity(45.0, 1000.0))
        expect = P.R_GAS * 250.0 / (P.M_DRY * g) * np.log(1000.0 / p) / 1e3
        np.testing.assert_allclose(z, expect, rtol=2e-4)

    def test_anchor_anywhere_gives_the_same_profile(self):
        c = _clim()
        a = P.hypsometric_heights(c["PRE"], c["TEM"], c["H2O"], 60.0, 0, 0.0)
        b = P.hypsometric_heights(c["PRE"], c["TEM"], c["H2O"], 60.0, 10, a[10])
        np.testing.assert_allclose(a, b, atol=1e-9)

    def test_moist_air_is_thicker(self):
        p = np.array([1000.0, 900.0])
        dry = P.hypsometric_heights(p, np.full(2, 290.0), np.zeros(2), 45.0, 0, 0.0)
        wet = P.hypsometric_heights(p, np.full(2, 290.0), np.full(2, 20000.0), 45.0, 0, 0.0)
        assert wet[1] / dry[1] - 1 == pytest.approx(0.02 * (1 - P.M_H2O / P.M_DRY), rel=0.02)

    def test_geometric_height_inverts_geopotential(self):
        lat, z = 64.0, 30000.0
        zf = np.linspace(0, z, 300001)
        phi = np.trapezoid(P.normal_gravity(lat, zf), zf)
        assert P.geometric_height(phi / P.G0, lat) == pytest.approx(z, abs=0.01)

    def test_tropopause(self):
        c = _clim()
        assert P.tropopause_height(c["HGT"], c["TEM"]) == pytest.approx(11.0, abs=0.1)


# =============================================================================
# Builders
# =============================================================================

class TestMergeSounding:

    def test_climatology_as_its_own_sounding_is_unchanged(self):
        c = _clim()
        atm, info = P.merge_sounding(c, _sounding_from_clim(c, 45.0), 45.0,
                                     min_spacing_km=0.0)
        assert info["dT_top"] == pytest.approx(0.0, abs=1e-9)
        assert info["h2o_ratio_top"] == pytest.approx(1.0, rel=1e-9)
        np.testing.assert_allclose(atm["HGT"], c["HGT"], atol=1e-6)
        for k in ("PRE", "TEM", "H2O", "CO2", "O3"):
            np.testing.assert_allclose(atm[k], c[k], rtol=1e-9)
        P.check_profile(atm)

    def test_offsets_taper_above_the_joins(self):
        c = _clim()
        s = _sounding_from_clim(c, 45.0)
        s = replace(s, temp=s.temp + 3.0, h2o=s.h2o * 2.0)
        atm, info = P.merge_sounding(c, s, 45.0, blend_km=2.0)
        assert info["dT_top"] == pytest.approx(3.0)
        assert info["z_h2o_top"] == pytest.approx(11.0, abs=0.1)    # the tropopause
        top = np.flatnonzero(atm["PRE"] == s.pres[-1])[0]
        z = atm["HGT"]
        dT = atm["TEM"] - np.interp(-np.log(atm["PRE"]), -np.log(c["PRE"]), c["TEM"])
        assert dT[top] == pytest.approx(3.0)
        assert dT[z > z[top] + 2.1] == pytest.approx(0.0, abs=1e-9)
        r = atm["H2O"] / np.exp(np.interp(-np.log(atm["PRE"]), -np.log(c["PRE"]), np.log(c["H2O"])))
        assert r[z < 10.5] == pytest.approx(2.0)
        assert r[z > 13.2] == pytest.approx(1.0)

    def test_heights_follow_the_temperature(self):
        # Without reported heights (anchored at the station elevation); with
        # them, the anchor follows the reported heights instead.
        c = _clim()
        s = replace(_sounding_from_clim(c, 45.0), hgt_gp=np.full(16, np.nan), elevation=0.0)
        warm, _ = P.merge_sounding(c, replace(s, temp=s.temp + 10.0), 45.0)
        cold, _ = P.merge_sounding(c, s, 45.0)
        i = np.argmin(abs(cold["PRE"] - 200.0))
        assert warm["HGT"][i] - cold["HGT"][i] == pytest.approx(0.47, abs=0.05)  # 10 K / ~250 K

    def test_thinning(self):
        c = _clim()
        s = _sounding_from_clim(c, 45.0)
        z = np.linspace(0, 16, 400)                     # 40 m apart
        p = np.exp(np.interp(z, c["HGT"], np.log(c["PRE"])))
        dense = Sounding(pres=p, temp=np.interp(z, c["HGT"], c["TEM"]),
                         h2o=np.interp(z, c["HGT"], c["H2O"]),
                         hgt_gp=np.full(z.size, np.nan), elevation=0.0, source="x")
        atm, info = P.merge_sounding(c, dense, 45.0, min_spacing_km=0.05)
        assert np.diff(atm["HGT"][:info["n_sounding"]]).min() >= 0.05 - 1e-9
        assert atm["PRE"][info["n_sounding"] - 1] == pytest.approx(p[-1])   # top kept

    def test_extend_to_the_observer(self):
        c = _clim()
        s = _sounding_from_clim(c, 45.0)
        s = Sounding(pres=s.pres[2:], temp=s.temp[2:], h2o=s.h2o[2:],
                     hgt_gp=s.hgt_gp[2:], source="x")     # starts at 2 km
        atm, _ = P.merge_sounding(c, s, 45.0)
        ext = P.extend_to(atm, 0.5, 45.0)
        assert ext["HGT"][0] == 0.5 and ext["PRE"][0] > atm["PRE"][0]
        assert ext["TEM"][0] == pytest.approx(atm["TEM"][0] + 6.5 * (atm["HGT"][0] - 0.5))
        assert P.extend_to(atm, 3.0, 45.0) is atm

    def test_a_sounding_above_the_climatology_is_refused(self):
        c = _clim()
        s = _sounding_from_clim(c, 45.0, top=100.0)
        with pytest.raises(SoundingError, match="above the climatology"):
            P.merge_sounding(c, s, 45.0)


class TestAdjustToObserver:

    def test_observations_reproduced_at_the_observer(self):
        c = _clim()
        for taper in P.TEMP_TAPERS:
            atm, info = P.adjust_to_observer(c, 0.3, 45.0, temp=295.0, rh=40.0,
                                             pres=990.0, temp_taper=taper)
            i = int(np.flatnonzero(np.isclose(atm["HGT"], 0.3))[0])
            assert atm["TEM"][i] == pytest.approx(295.0)
            assert atm["PRE"][i] == pytest.approx(990.0)
            e = atm["H2O"][i] * 1e-6 * atm["PRE"][i]
            assert 100 * e / saturation_vapour_pressure(atm["TEM"][i] - 273.15) \
                == pytest.approx(40.0)
            assert info["p_profile"] != pytest.approx(990.0)   # the offset is real
            P.check_profile(atm)

    def test_pressure_scales_the_whole_column(self):
        c = _clim()
        atm, info = P.adjust_to_observer(c, 0.0, 45.0, pres=1.01 * c["PRE"][0])
        np.testing.assert_allclose(atm["PRE"], 1.01 * c["PRE"], rtol=1e-12)
        assert info["pres_factor"] == pytest.approx(1.01)
        np.testing.assert_allclose(atm["TEM"], c["TEM"])
        assert atm["HGT"][0] == pytest.approx(0.0)
        assert atm["HGT"][-1] > c["HGT"][-1]        # more air above: rebuilt heights rise

    def test_climatology_tapers_temperature_at_the_tropopause(self):
        c = _clim()
        atm, info = P.adjust_to_observer(c, 0.0, 45.0, temp=298.0, rh=90.0)
        assert info["z_taper_T"] == pytest.approx(11.0, abs=0.1)
        assert atm["PRE"].size == c["PRE"].size          # observer on a level
        np.testing.assert_allclose(atm["TEM"][c["HGT"] >= 11.0], c["TEM"][c["HGT"] >= 11.0])
        np.testing.assert_allclose(atm["H2O"][c["HGT"] >= 2.0], c["H2O"][c["HGT"] >= 2.0])
        assert atm["TEM"][0] == pytest.approx(298.0)
        mid = (c["HGT"] > 2.5) & (c["HGT"] < 10.0)
        assert np.all(atm["TEM"][mid] > c["TEM"][mid])   # still offset above 2 km

    def test_sounding_tapers_temperature_over_the_boundary_layer(self):
        c = _clim()
        z = c["HGT"]
        z_obs = float(z[1])                                  # ~1 km, on a level
        atm, info = P.adjust_to_observer(c, z_obs, 45.0, temp=c["TEM"][1] + 3.0,
                                         temp_taper="boundary")
        assert info["z_taper_T"] == pytest.approx(z_obs + P.BOUNDARY_KM)
        assert atm["TEM"].size == c["TEM"].size
        # level by level (the rebuilt heights move): no offset from 2 km above
        # the observer, not the ground, and an offset below that
        top = z >= z_obs + P.BOUNDARY_KM - 1e-9
        np.testing.assert_allclose(atm["TEM"][top], c["TEM"][top])
        below = (z > z_obs) & ~top
        assert below.any() and np.all(atm["TEM"][below] > c["TEM"][below])
        assert atm["TEM"][1] == pytest.approx(c["TEM"][1] + 3.0)

    def test_divergence_warns_and_applies(self, caplog):
        c = _clim()
        with caplog.at_level(logging.WARNING, logger="plumeIR.atmosphere.profile"):
            P.adjust_to_observer(c, 0.0, 45.0, temp=c["TEM"][0] + 4.9,
                                 pres=c["PRE"][0] - 4.9)
        assert caplog.text == ""
        with caplog.at_level(logging.WARNING, logger="plumeIR.atmosphere.profile"):
            atm, _ = P.adjust_to_observer(c, 0.0, 45.0, temp=c["TEM"][0] + 6.0,
                                          pres=c["PRE"][0] - 6.0)
        assert "obs_temp" in caplog.text and "obs_pres" in caplog.text
        assert atm["TEM"][0] == pytest.approx(c["TEM"][0] + 6.0)

    def test_nothing_given_changes_nothing(self):
        c = _clim()
        atm, info = P.adjust_to_observer(c, 0.0, 45.0)
        assert atm is c and info == {}

    def test_unknown_taper(self):
        with pytest.raises(ValueError, match="temp_taper"):
            P.adjust_to_observer(_clim(), 0.0, 45.0, temp=290.0, temp_taper="surface")


class TestWriting:

    def test_round_trip_keeps_small_values(self, tmp_path):
        rfm = pytest.importorskip("rfmwrapper")
        c = _clim()
        c["PRE"] = c["PRE"].copy()
        c["PRE"][-1] = 2.26e-5
        path = P.write_profile(c, tmp_path, ["a header"])
        back = rfm.readAtm(str(path))
        for k in ("HGT", "PRE", "TEM", "H2O", "CO2", "O3"):
            np.testing.assert_allclose(back[k], c[k], rtol=1e-6)
        assert path.name.startswith("profile_")
        # same content, another header: the same file
        assert P.write_profile(c, tmp_path, ["another"]) == path


# =============================================================================
# Sounding search (no network)
# =============================================================================

class TestFindSounding:

    def test_launch_times_nearest_first(self):
        t = datetime(2021, 8, 12, 14, 30, tzinfo=UTC)
        out = F.launch_times(t, 12.0)
        assert [x.hour for x in out] == [12, 18, 6, 0]
        assert out[-1].day == 13
        tie = F.launch_times(datetime(2021, 8, 12, 15, 0, tzinfo=UTC), 3.0)
        assert [x.hour for x in tie] == [12, 18]             # earlier first

    def test_distance(self):
        assert F.distance_km(0.0, 0.0, [0.0], [1.0])[0] == pytest.approx(111.19, abs=0.01)

    @pytest.fixture
    def fake_archive(self, monkeypatch):
        calls = []
        stations = [
            {"stationid": "04018", "name": "Keflavik", "lat": 63.97, "lon": -22.6, "src": "BUFR"},
            {"stationid": "04089", "name": "Egilsstadir", "lat": 65.28, "lon": -14.40, "src": "BUFR"},
            {"stationid": "9999", "name": "drop", "lat": 63.86, "lon": -22.3, "src": "FM37"},
        ]
        csv = (b"time,longitude,latitude,pressure_hPa,geopotential height_m,temperature_C,"
               b"dew point temperature_C\n2021-08-12 11:02:00,,,1000.0,73,12.2,9.8\n"
               b"2021-08-12 11:02:00,,,850.0,1414,5.0,2.1\n")

        def get(url):
            calls.append(url)
            if "sounding_json" in url:
                return json.dumps({"stations": stations if "12%3A00" in url else []}).encode()
            return csv
        monkeypatch.setattr(F, "_get", get)
        return calls

    def test_nearest_station_at_the_nearest_launch(self, tmp_path, fake_archive):
        c = F.find_sounding(63.8647, -22.3233, datetime(2021, 8, 12, 14, 30, tzinfo=UTC),
                            tmp_path)
        assert c.station == "04018" and c.launch.hour == 12
        assert c.distance_km == pytest.approx(18, abs=1)
        assert c.offset_hours == -2.5 and c.path.exists()
        n = len(fake_archive)
        F.find_sounding(63.8647, -22.3233, datetime(2021, 8, 12, 14, 30, tzinfo=UTC), tmp_path)
        assert len(fake_archive) == n                      # all from the cache

    def test_nothing_near_enough(self, tmp_path, fake_archive):
        with pytest.raises(SoundingError, match="sounding_max_km"):
            F.find_sounding(0.0, 0.0, datetime(2021, 8, 12, 12, tzinfo=UTC), tmp_path)

    def test_service_down_says_how_to_do_it_by_hand(self, tmp_path, monkeypatch):
        def down(url):
            raise SoundingError(f"{url} failed after 4 attempts (HTTP 503)")
        monkeypatch.setattr(F, "_get", down)
        with pytest.raises(SoundingError, match="by hand.*sounding"):
            F.find_sounding(63.86, -22.32, datetime(2021, 8, 12, 12, tzinfo=UTC), tmp_path)


# =============================================================================
# Run wiring
# =============================================================================

def _solar_geometry(atm_path: Path, **kw):
    from plumeIR.config.objects import SolarGeometry
    return SolarGeometry(obs_height=0.05, atm_path=atm_path, lat=63.86, lon=-22.32, **kw)


class TestPrepareProfile:

    @pytest.fixture
    def clim_file(self, tmp_path):
        pytest.importorskip("rfmwrapper")
        return P.write_profile(_clim(), tmp_path / "clim", ["climatology"])

    def test_no_sounding_changes_nothing(self, clim_file, tmp_path):
        g = _solar_geometry(clim_file)
        assert prepare_profile(g, [], tmp_path) == (g, None)

    def test_file(self, clim_file, tmp_path):
        c = _clim()
        s = _text(tmp_path / "s.txt", [(1013.0, 0.0, 15.0, 5.0, None, None),
                                       (900.0, 990.0, 8.0, 0.0, None, None),
                                       (500.0, 5600.0, -22.0, -40.0, None, None)])
        g = _solar_geometry(clim_file, sounding=str(s))
        g2, rec = prepare_profile(g, [], tmp_path)
        assert isinstance(rec, ProfileRecord) and rec.mode == "file"
        assert g2.atm_path == rec.path and rec.path.parent == tmp_path / "profiles"
        assert any("sounding file" in ln for ln in rec.summary_lines())
        assert g2.sounding == str(s)

    def test_measurements_alone_move_the_climatology(self, clim_file, tmp_path):
        g = _solar_geometry(clim_file, obs_temp=290.0, obs_pres=1000.0)
        g2, rec = prepare_profile(g, [], tmp_path)
        assert rec.mode == "climatology" and rec.info["dT"] != 0
        assert rec.info["z_taper_T"] > 5.0                 # the tropopause
        assert rec.observer == {"obs_temp": 290.0, "obs_pres": 1000.0}
        assert any("moved to" in ln for ln in rec.summary_lines())
        assert g2.atm_path == rec.path

    def test_auto_needs_utc_times(self):
        class S:
            time_utc = None
        with pytest.raises(SoundingError, match="utc_offset"):
            series_time([S()])

    def test_run_time_is_the_median(self):
        class S:
            def __init__(self, t):
                self.time_utc = t
        t0 = datetime(2021, 8, 12, 14, tzinfo=UTC)
        assert series_time([S(t0), S(t0 + timedelta(hours=1)), S(t0 + timedelta(hours=5))]) \
            == t0 + timedelta(hours=1)


# =============================================================================
# Config
# =============================================================================

class TestConfig:

    def _check(self, **geom):
        from plumeIR.config.validator import _check_sounding
        errors: list[str] = []
        _check_sounding(errors, geom)
        return errors

    def test_rules(self):
        assert self._check() == []
        assert any("lat" in e for e in self._check(sounding="x.csv"))
        assert any("lon" in e for e in self._check(sounding="auto", lat=60.0))
        assert self._check(sounding="auto", lat=60.0, lon=-20.0) == []
        # a measurement moves the profile: the hydrostatic heights need lat
        for key in ("obs_temp", "obs_pres", "obs_rh", "obs_log"):
            assert any("GEOMETRY.lat" in e for e in self._check(**{key: 1.0}))
        assert self._check(obs_temp=290.0, lat=60.0) == []

    def _observer(self, gtype, **geom):
        from plumeIR.config.validator import _check_observer
        errors: list[str] = []
        _check_observer(errors, geom, gtype)
        return errors

    def test_observer_rules(self):
        errs = self._observer("layer")
        assert any("GEOMETRY.obs_temp: required" in e for e in errs)
        assert any("GEOMETRY.obs_pres: required" in e for e in errs)
        assert self._observer("layer", obs_temp=284.0, obs_pres=973.0) == []
        assert self._observer("layer", obs_log="log.csv") == []      # columns: builder
        assert self._observer("emission") == [] and self._observer("solar") == []
        assert any("dt_prox_from" in e for e in
                   self._observer("emission", obs_log="log.csv", dt_prox_from="opaque_bt"))
        assert self._observer("emission", obs_temp=290.0, dt_prox_from="opaque_bt") == []

    def test_keywords_are_not_paths(self, tmp_path):
        from plumeIR.config.paths import resolve_config_paths
        raw = {"GEOMETRY": {"sounding": "auto"}}
        assert resolve_config_paths(raw, tmp_path)["GEOMETRY"]["sounding"] == "auto"
        raw = {"GEOMETRY": {"sounding": "s.csv"}}
        assert Path(resolve_config_paths(raw, tmp_path)["GEOMETRY"]["sounding"]).is_absolute()
