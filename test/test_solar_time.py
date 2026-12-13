"""
Tests for phase S2 of the solar geometry:
UTC times from the ``*DATA`` keys, the Bruker OPUS time convention, the
per-spectrum sun observation (elevation, uncertainty, ``min_elev``) and the
solar config rules.

Run with:  pytest test/test_solar_time.py -v
"""

from __future__ import annotations

import logging
from dataclasses import replace
from datetime import datetime, timedelta, timezone
from pathlib import Path

import numpy as np
import pytest

from plumeIR.config.objects import FitWindowConfig, SolarGeometry
from plumeIR.config.parser import read_config
from plumeIR.config.validator import validate
from plumeIR.ephemeris import (
    EPHEMERIS_SIGMA, VISIBLE_RANGES, pointing_shift, solar_position, visible_range,
)
from plumeIR.exceptions import ConfigError, PlumeIRError
from plumeIR.preprocess.sun import observe_sun as _observe_sun
from plumeIR.preprocess.sun_fraction import (
    MIN_RANGE_COVERAGE, full_sun_series, full_sun_trailing, measure_sun_fraction,
    sun_fraction, sun_levels,
)
from plumeIR.spectra.spectrum import Spectrum, SpectrumType
from plumeIR.spectra.timing import assign_utc_times, utc_time

from data_paths import BRUKER_BBC, SOLAR_DIR

SITE = dict(lat=63.8647, lon=-22.3233)


def _spectrum(t: datetime | None, level: float = 1.0, **kw) -> Spectrum:
    """A flat spectrum over 2400-2700 cm⁻¹ at signal ``level``."""
    x = np.linspace(2400.0, 2700.0, 301)
    return Spectrum(x=x, y=np.full(x.size, level), x_unit="wn", timestamp=t,
                    filename=Path(f"s_{level}_{t}.spc"), spec_type=SpectrumType.SBM, **kw)


def _window() -> FitWindowConfig:
    return FitWindowConfig(label="FIT0", wn_start=2450.0, wn_stop=2550.0,
                           atm_gases=("H2O",), plume_gases=(), plume_aero=(),
                           targets=(), polydeg=2)


def _nir_window() -> FitWindowConfig:
    return FitWindowConfig(label="FIT0", wn_start=4200.0, wn_stop=4300.0,
                           atm_gases=("CO2",), plume_gases=(), plume_aero=(),
                           targets=(), polydeg=2)


def _geometry(**kw) -> SolarGeometry:
    return SolarGeometry(obs_height=0.05, atm_path=Path("sas.atm"), **kw)


def observe_sun(spectra, geometry, windows, **settings):
    """The two steps of ``prepare_run``: measure the fractions, observe the sun."""
    return _observe_sun(spectra, geometry, measure_sun_fraction(spectra, windows, **settings))


class TestUtcTime:

    def test_offset_and_clock(self):
        s = _spectrum(datetime(2021, 8, 12, 14, 21, 5))
        t = utc_time(s, utc_offset=1.0, clock_offset_s=30.0)
        assert t == datetime(2021, 8, 12, 13, 21, 35, tzinfo=timezone.utc)

    def test_unknown_zone_gives_none(self):
        assert utc_time(_spectrum(datetime(2021, 8, 12, 14, 21)), None) is None

    def test_file_zone_used_when_key_absent(self):
        s = _spectrum(datetime(2019, 9, 11, 18, 28, 36), recorded_utc_offset=0.0)
        assert utc_time(s, None) == datetime(2019, 9, 11, 18, 28, 36, tzinfo=timezone.utc)

    def test_mid_acquisition_with_duration(self):
        s = _spectrum(datetime(2019, 9, 11, 18, 28, 36), recorded_utc_offset=0.0,
                      duration_s=8.0)
        assert utc_time(s, None) == datetime(2019, 9, 11, 18, 28, 40, tzinfo=timezone.utc)

    def test_key_overrides_file_with_warning(self, caplog):
        s = _spectrum(datetime(2019, 9, 11, 18, 28, 36), recorded_utc_offset=0.0)
        with caplog.at_level(logging.WARNING, logger="plumeIR.spectra.timing"):
            out = assign_utc_times([s], utc_offset=2.0)
        assert out[0].time_utc == datetime(2019, 9, 11, 16, 28, 36, tzinfo=timezone.utc)
        assert "overrides the zone" in caplog.text

    def test_inputs_unchanged(self):
        s = _spectrum(datetime(2021, 8, 12, 14, 21))
        assign_utc_times([s], utc_offset=1.0)
        assert s.time_utc is None

    def test_survives_trim(self):
        s = assign_utc_times([_spectrum(datetime(2021, 8, 12, 14, 21))], 1.0)[0]
        assert s.trim(2450, 2500).time_utc == s.time_utc


@pytest.mark.skipif(not BRUKER_BBC.exists(), reason="Bruker data not present")
def test_bruker_times_are_utc():
    """OPUS TIM equals the Unix start time SRT read as UTC; the (GMT+2) is a label."""
    from brukeropusreader import read_file
    from plumeIR.spectra.spectrum import read_spectrum
    s = read_spectrum(BRUKER_BBC)
    srt = float(read_file(str(BRUKER_BBC))["Instrument"]["SRT"])
    assert s.recorded_utc_offset == 0.0
    assert s.duration_s == pytest.approx(7.451, abs=1e-3)
    as_utc = s.timestamp.replace(tzinfo=timezone.utc).timestamp()
    assert as_utc == pytest.approx(srt, abs=1e-3)


@pytest.mark.skipif(not (SOLAR_DIR / "set2").exists(), reason="solar data not present")
def test_midac_solar_set2_times():
    """Set 2's first spectrum at UTC+1 is 13:21:05.586 UTC, sun at 40.875°."""
    from plumeIR.spectra.spectrum import read_spectrum
    f = sorted((SOLAR_DIR / "set2" / "sbm").glob("*.spc"))[0]
    s = assign_utc_times([read_spectrum(f)], utc_offset=1.0)[0]
    assert s.recorded_utc_offset is None and s.duration_s is None
    assert s.time_utc == datetime(2021, 8, 12, 13, 21, 5, 586000, tzinfo=timezone.utc)
    obs = observe_sun([s], _geometry(**SITE), [_window()])[0]
    assert obs.sun.elevation == pytest.approx(40.875, abs=0.01)


class TestPointing:

    def test_limits(self):
        assert pointing_shift(1.0, 0.2634) == pytest.approx(0.0, abs=1e-12)
        assert pointing_shift(0.0, 0.2634) == pytest.approx(0.2634)

    @pytest.mark.parametrize("fraction, circular_field", [
        (0.9, 0.024), (0.7, 0.067), (0.5, 0.113), (0.3, 0.161), (0.1, 0.216)])
    def test_matches_circular_field_stop(self, fraction, circular_field):
        """Straight-edge model against a 0.60° field stop."""
        assert pointing_shift(fraction, 0.2634) == pytest.approx(circular_field, rel=0.05)

    def test_visible_fraction_clipped(self):
        f = sun_fraction(lv := np.array([0.5, 1.2] + [1.0] * 38), full_sun_series(lv))   # P95 = 1.0
        assert f[1] == 1.0 and f[0] == pytest.approx(0.5)


class TestObserveSun:

    def _series(self, start: datetime, n: int, minutes: float = 10.0) -> list[Spectrum]:
        ts = [start + timedelta(minutes=minutes * k) for k in range(n)]
        return [replace(_spectrum(None), time_utc=t, filename=Path(f"s{k}.spc"))
                for k, t in enumerate(ts)]

    def test_elevation_is_the_ephemeris(self):
        sp = self._series(datetime(2021, 8, 12, 13, 0, tzinfo=timezone.utc), 3)
        out = observe_sun(sp, _geometry(**SITE), [_window()])
        ref = solar_position([s.time_utc for s in sp], **SITE)
        np.testing.assert_allclose([s.sun.elevation for s in out], ref.elevation)
        np.testing.assert_allclose([s.sun.azimuth for s in out], ref.azimuth)

    def test_min_elev_drops(self, caplog):
        # 2021-08-12 evening: the sun sets through 10° around 19:45 UTC
        sp = self._series(datetime(2021, 8, 12, 18, 0, tzinfo=timezone.utc), 24)
        with caplog.at_level(logging.WARNING, logger="plumeIR.preprocess.sun"):
            out = observe_sun(sp, _geometry(**SITE, min_elev=10.0), [_window()])
        assert 0 < len(out) < len(sp)
        assert min(s.sun.elevation for s in out) >= 10.0
        assert "below min_elev" in caplog.text

    def test_all_below_raises(self):
        sp = self._series(datetime(2021, 8, 12, 23, 0, tzinfo=timezone.utc), 2)
        with pytest.raises(PlumeIRError, match="below GEOMETRY.min_elev"):
            observe_sun(sp, _geometry(**SITE), [_window()])

    def test_missing_time_raises(self):
        with pytest.raises(PlumeIRError, match="utc_offset"):
            observe_sun([_spectrum(datetime(2021, 8, 12, 14, 0))], _geometry(**SITE),
                        [_window()])

    def test_fixed_elevation(self):
        out = observe_sun([_spectrum(None)], _geometry(elev=30.0, tracking="active",
                                                       pointing_error=0.01), [_window()])
        assert out[0].sun.elevation == 30.0
        assert out[0].sun.airmass == pytest.approx(2.0)
        assert out[0].sun.sigma_elev == pytest.approx(0.01)

    def test_active_tracking_sigma(self):
        sp = self._series(datetime(2021, 8, 12, 13, 0, tzinfo=timezone.utc), 2)
        out = observe_sun(sp, _geometry(**SITE, tracking="active", pointing_error=0.05),
                          [_window()])
        assert out[0].sun.sigma_elev == pytest.approx(np.hypot(EPHEMERIS_SIGMA, 0.05))

    def test_manual_dim_spectrum_less_certain(self):
        sp = [replace(_spectrum(None, level=lv), time_utc=datetime(
                  2021, 8, 12, 13, k, tzinfo=timezone.utc), filename=Path(f"s{k}.spc"))
              for k, lv in enumerate([1.0] * 19 + [0.4])]
        out = observe_sun(sp, _geometry(**SITE), [_window()])
        assert out[0].sun.sun_fraction_mir == pytest.approx(1.0)
        assert out[0].sun.sigma_elev == pytest.approx(EPHEMERIS_SIGMA)
        assert out[-1].sun.sun_fraction_mir == pytest.approx(0.4)
        assert out[-1].sun.sigma_elev > 0.05


def _wide(level_mir: float, level_nir: float, k: int, lines: float = 0.0) -> Spectrum:
    """A spectrum over 1500-6000 cm⁻¹: flat MIR and NIR continua at their
    levels, with absorption lines covering ``lines`` of the MIR range."""
    x = np.arange(1500.0, 6000.0, 0.25)
    y = np.where(x >= 4000.0, level_nir, level_mir)
    if lines:
        mir = (x >= 1750.0) & (x < 3000.0)
        y = np.where(mir & ((x % 10.0) < 10.0 * lines), 0.05 * y, y)
    return Spectrum(x=x, y=y, x_unit="wn", timestamp=None, filename=Path(f"w{k}.spc"),
                    spec_type=SpectrumType.SBM,
                    time_utc=datetime(2021, 8, 12, 13, k, tzinfo=timezone.utc))


class TestVisibleRanges:
    """MIR 1750-3000 and NIR ≥ 4000 cm⁻¹."""

    def test_window_range_by_centre(self):
        assert visible_range(2500.0) == "mir"
        assert visible_range(900.0) == "mir"        # thermal IR takes the MIR fraction
        assert visible_range(3999.0) == "mir"
        assert visible_range(4000.0) == "nir"
        assert visible_range(6300.0) == "nir"

    def test_ranges_measured_separately(self):
        sp = [_wide(1.0, 1.0, k) for k in range(19)] + [_wide(0.8, 0.6, 19)]
        f = measure_sun_fraction(sp, [_window(), _nir_window()]).fraction
        assert set(f) == set(VISIBLE_RANGES)
        assert f["mir"][-1] == pytest.approx(0.8) and f["nir"][-1] == pytest.approx(0.6)

    def test_uncovered_range_is_nan(self):
        sp = [_spectrum(None)]                      # 2400-2700: MIR only
        f = measure_sun_fraction(sp, [_window(), _nir_window()]).fraction
        assert np.isfinite(f["mir"]).all() and np.isnan(f["nir"]).all()

    def test_minimum_coverage(self):
        x = np.linspace(2800.0, 2800.0 + 0.9 * MIN_RANGE_COVERAGE, 200)  # 1750-3000 cut short
        s = Spectrum(x=x, y=np.ones_like(x), x_unit="wn", timestamp=None,
                     filename=Path("short.spc"), spec_type=SpectrumType.SBM)
        assert np.isnan(sun_levels([s], VISIBLE_RANGES["mir"])).all()

    def test_lines_do_not_pull_the_level_down(self):
        """The 98th percentile reads the continuum where a median would not."""
        clean = sun_levels([_wide(1.0, 1.0, 0)], VISIBLE_RANGES["mir"])[0]
        lined = sun_levels([_wide(1.0, 1.0, 1, lines=0.6)], VISIBLE_RANGES["mir"])[0]
        assert lined == pytest.approx(clean)

    def test_min_sun_fraction_uses_the_windows_range(self):
        sp = [_wide(1.0, 1.0, k) for k in range(19)] + [_wide(1.0, 0.1, 19)]
        nir = _nir_window()
        assert len(observe_sun(sp, _geometry(**SITE), [_window()], min_sun_fraction=0.2)) == 20
        out = observe_sun(sp, _geometry(**SITE), [nir], min_sun_fraction=0.2)
        assert len(out) == 19
        assert out[0].sun.sun_fraction(4250.0) == pytest.approx(1.0)

    def test_only_the_ranges_the_windows_use(self):
        """A MIR run carries no NIR fraction, in the spectra or the table."""
        from plumeIR.series.folder import observation_table
        sp = [_wide(1.0, 1.0, k) for k in range(20)]
        out = observe_sun(sp, _geometry(**SITE), [_window()])     # a MIR window
        assert np.isfinite(out[0].sun.sun_fraction_mir)
        assert np.isnan(out[0].sun.sun_fraction_nir)
        cols = observation_table(out).columns
        assert "sun_fraction_mir" in cols and "sun_fraction_nir" not in cols


def _solar_config(extra_data: str = "", extra_geom: str = "") -> str:
    return f"""
*DATA
data_dir : /tmp
{extra_data}

*MODEL
*GEOMETRY
type       : solar
obs_height : 0.05
atm_path   : /tmp/none.atm
{extra_geom}

*RETRIEVAL

*FIT0
fit         : True
fit_window  : 2465, 2540
atm_gases   : H2O
plume_gases : None
plume_aero  : None
targets     : H2O
polydeg     : 2
"""


class TestSolarConfig:

    def _validate(self, text: str, tmp_path: Path) -> None:
        path = tmp_path / "c.ini"
        path.write_text(text, encoding="utf-8")
        raw = read_config(path)
        raw["GEOMETRY"].pop("atm_path", None)    # existence is not under test
        validate(raw)

    def _errors(self, text: str, tmp_path: Path) -> str:
        with pytest.raises(ConfigError) as exc:
            self._validate(text, tmp_path)
        return str(exc.value)

    def test_needs_site_and_offset(self, tmp_path):
        msg = self._errors(_solar_config(), tmp_path)
        assert "GEOMETRY.lat" in msg and "GEOMETRY.lon" in msg and "DATA.utc_offset" in msg

    def _passes(self, text: str, tmp_path: Path) -> None:
        path = tmp_path / "c.ini"
        path.write_text(text, encoding="utf-8")
        raw = read_config(path)
        raw["GEOMETRY"]["atm_path"] = str(path)          # any existing file
        validate(raw)

    def test_complete_passes(self, tmp_path):
        self._passes(_solar_config("utc_offset : 1", "lat : 63.86\nlon : -22.32"),
                     tmp_path)

    def test_fixed_elev_needs_neither(self, tmp_path):
        self._passes(_solar_config("", "elev : 30"), tmp_path)

    def test_tracking_choices(self, tmp_path):
        msg = self._errors(_solar_config("utc_offset : 1",
                                         "lat : 63.86\nlon : -22.32\ntracking : laser"),
                           tmp_path)
        assert "tracking" in msg

    def test_utc_offset_range(self, tmp_path):
        msg = self._errors(_solar_config("utc_offset : 25",
                                         "lat : 63.86\nlon : -22.32"), tmp_path)
        assert "utc_offset" in msg


class TestMinSignal:
    """*PREPROCESS min_sun_fraction (2026-12-01): 0.2 is where set 2's fits break."""

    def _series(self, levels: list[float]) -> list[Spectrum]:
        return [replace(_spectrum(None, level=lv), time_utc=datetime(
                    2021, 8, 12, 13, k, tzinfo=timezone.utc), filename=Path(f"s{k}.spc"))
                for k, lv in enumerate(levels)]

    def test_drops_dim_spectra(self, caplog):
        sp = self._series([1.0] * 18 + [0.1, 0.3])
        with caplog.at_level(logging.WARNING, logger="plumeIR.preprocess.sun"):
            out = observe_sun(sp, _geometry(**SITE), [_window()], min_sun_fraction=0.2)
        assert [s.filename.name for s in out] == [f"s{k}.spc" for k in range(18)] + ["s19.spc"]
        assert "1 of 20 spectra below min_sun_fraction" in caplog.text

    def test_zero_keeps_every_spectrum(self):
        sp = self._series([1.0] * 18 + [0.1, 0.3])
        assert len(observe_sun(sp, _geometry(**SITE), [_window()], min_sun_fraction=0.0)) == 20

    def test_applies_to_active_tracking(self):
        sp = self._series([1.0] * 19 + [0.1])
        out = observe_sun(sp, _geometry(**SITE, tracking="active", pointing_error=0.01),
                          [_window()], min_sun_fraction=0.2)
        assert len(out) == 19
        assert out[0].sun.sun_fraction_mir == pytest.approx(1.0)
        assert out[0].sun.sigma_elev == pytest.approx(np.hypot(EPHEMERIS_SIGMA, 0.01))

    def test_nothing_left_raises(self):
        sp = self._series([1.0, 1.0])
        with pytest.raises(PlumeIRError, match="below PREPROCESS.min_sun_fraction"):
            observe_sun(sp, _geometry(**SITE), [_window()], min_sun_fraction=1.01)

    def test_default_from_config(self, tmp_path):
        from plumeIR.config.builder import build_preprocess
        from plumeIR.config.objects import GeometryType
        assert build_preprocess({}, GeometryType.SOLAR).min_sun_fraction == 0.2
        assert build_preprocess({"min_sun_fraction": 0.0}, GeometryType.SOLAR).min_sun_fraction == 0.0

    def test_old_name_read(self):
        from plumeIR.config.parser import migrate_renamed_keys
        out = migrate_renamed_keys({"PREPROCESS": {"min_signal": 0.3}})
        assert out["PREPROCESS"] == {"min_sun_fraction": 0.3}


class TestFullSun:
    """*PREPROCESS full_sun, and the partial-sun flag."""

    def _series(self, levels: list[float], minutes: float = 1.0) -> list[Spectrum]:
        t0 = datetime(2021, 8, 12, 13, 0, tzinfo=timezone.utc)
        return [replace(_spectrum(None, level=lv), time_utc=t0 + timedelta(minutes=minutes * k),
                        filename=Path(f"s{k}.spc")) for k, lv in enumerate(levels)]

    def test_trailing_uses_no_later_spectrum(self):
        levels = [1.0] * 15 + [0.5] * 5
        short = measure_sun_fraction(self._series(levels), [_window()], full_sun="trailing")
        longer = measure_sun_fraction(self._series(levels + [9.0] * 5), [_window()],
                                      full_sun="trailing")
        np.testing.assert_array_equal(short.fraction["mir"], longer.fraction["mir"][:20])

    def test_trailing_forgets_the_old(self):
        full = full_sun_trailing(np.array([2.0, 1.0, 1.0]), np.array([0.0, 600.0, 7200.0]), 60.0)
        assert full[1] > 1.5 and full[2] == pytest.approx(1.0)

    def test_long_trailing_window_ends_at_the_series_level(self):
        levels = list(np.linspace(0.4, 1.0, 30))
        a = measure_sun_fraction(self._series(levels), [_window()])
        b = measure_sun_fraction(self._series(levels), [_window()], full_sun="trailing")
        assert b.full_level["mir"][-1] == a.full_level["mir"][-1]

    def test_trailing_flags_instead_of_skipping(self):
        sp = self._series([1.0] * 19 + [0.1])
        kw = dict(min_sun_fraction=0.2)
        assert len(observe_sun(sp, _geometry(**SITE), [_window()], **kw)) == 19
        out = observe_sun(sp, _geometry(**SITE), [_window()], full_sun="trailing", **kw)
        assert len(out) == 20 and out[-1].sun.below_min and not out[0].sun.below_min

    def test_provisional_start(self):
        f = measure_sun_fraction(self._series([1.0] * 15), [_window()], full_sun="trailing",
                                 full_sun_warmup=10)
        assert f.provisional.tolist() == [True] * 10 + [False] * 5
        assert not measure_sun_fraction(self._series([1.0] * 15), [_window()]).provisional.any()

    def test_trailing_needs_times(self):
        with pytest.raises(PlumeIRError, match="acquisition time"):
            measure_sun_fraction([_spectrum(None)], [_window()], full_sun="trailing")

    def test_partial_sun_flagged(self, caplog):
        from plumeIR.series.folder import observation_table
        sp = self._series([1.0] * 18 + [0.95, 0.6])
        with caplog.at_level(logging.WARNING, logger="plumeIR.preprocess.sun"):
            out = observe_sun(sp, _geometry(**SITE), [_window()])
        t = observation_table(out)
        assert t["sun_partial"].tolist() == [False] * 19 + [True]
        assert "sun_below_min" not in t          # none fitted below the minimum
        assert "1 of 20 spectra fitted have part of the sun out of view" in caplog.text

    def test_table_and_summary(self):
        f = measure_sun_fraction(self._series([1.0] * 18 + [0.6, 0.1]), [_window()],
                                 min_sun_fraction=0.2)
        t = f.table([f"s{k}" for k in range(20)])
        assert {"sun_level_mir", "full_sun_level_mir", "sun_fraction_mir"} <= set(t)
        text = "\n".join(f.summary_lines())
        assert "1 of 20 below min_sun_fraction 0.2 (skipped)" in text
        assert "1 of the other 19 with part of the sun" in text

    @pytest.mark.parametrize("column", ["sun_fraction_mir", "sun_visible_fraction_mir",
                                        "sun_visible_fraction"])
    def test_analysis_reads_old_column_names(self, tmp_path, column):
        from plumeIR.analysis.xgas import full_sun_mask, read_observations
        (tmp_path / "results_wide.csv").write_text(
            f"spectrum_id,{column}\na,1.0\nb,0.5\nc,\n")
        obs = read_observations(tmp_path)
        assert full_sun_mask(obs, ["a", "b", "c"], 0.9).tolist() == [True, False, True]
        assert full_sun_mask(obs[[]], ["a"], 0.9) is None
