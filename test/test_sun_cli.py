"""
Tests for ``plumeIR sun`` (plumeIR.cli.sun) and the command line's early check
for the solar line spectrum.

Run with:  pytest test/test_sun_cli.py -v
"""

from __future__ import annotations

from datetime import datetime, timedelta, timezone
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

import plumeIR.cli.main as cli
import plumeIR.cli.sun as sun_cli
import plumeIR.series.sun_check as sun_check
from plumeIR.config.objects import FitWindowConfig, LayerGeometry, SolarGeometry
from plumeIR.exceptions import ReferenceComputationError
from plumeIR.preprocess.sun_fraction import measure_sun_fraction
from plumeIR.reference import solar_spectrum
from plumeIR.spectra.spectrum import Spectrum, SpectrumType

LEVELS = [1.0, 1.0, 1.0, 0.5, 0.1]      # full sun x3, partial, too dim


@pytest.fixture
def config(tmp_path, monkeypatch) -> Path:
    """A solar config file whose loading is replaced by five flat spectra."""
    path = tmp_path / "solar.ini"
    path.write_text("*GEOMETRY\n")
    atlas = tmp_path / "atlas.txt"
    atlas.write_text("2400 1.0\n")
    monkeypatch.setattr(solar_spectrum, "ATLAS_LOCATIONS", (atlas,))
    _load(monkeypatch, start=datetime(2021, 8, 12, 13, 0, tzinfo=timezone.utc))
    return path


def _load(monkeypatch, start: datetime) -> None:
    x = np.linspace(2400.0, 2700.0, 301)
    spectra = [Spectrum(x=x, y=np.full(x.size, level), x_unit="wn",
                        timestamp=datetime(2021, 8, 12, 14, i), filename=Path(f"s{i}.spc"),
                        spec_type=SpectrumType.SBM, time_utc=start + timedelta(minutes=i))
               for i, level in enumerate(LEVELS)]
    window = FitWindowConfig(label="FIT0", wn_start=2450.0, wn_stop=2550.0,
                             atm_gases=("H2O",), plume_gases=(), plume_aero=(),
                             targets=(), polydeg=2)
    geometry = SolarGeometry(obs_height=0.05, atm_path=Path("sas.atm"),
                             lat=63.8647, lon=-22.3233)
    fractions = measure_sun_fraction(spectra, [window], min_sun_fraction=0.2)
    monkeypatch.setattr(sun_check, "build_from_config", lambda c: {"geometry": geometry})
    monkeypatch.setattr(sun_check, "prepare_spectra", lambda cfg: (spectra, spectra, fractions))


def test_report_and_table(config, tmp_path, capsys):
    csv = tmp_path / "out" / "sun.csv"
    assert cli.main(["sun", str(config), "--csv", str(csv)]) == 0
    out = capsys.readouterr().out
    assert "2021-08-12 13:00:00 UTC (file clock 14:00:00)" in out
    assert "to fit          4 spectra" in out
    table = pd.read_csv(csv)
    assert table["fitted"].tolist() == [True, True, True, True, False]
    assert table["sun_partial"].tolist() == [False, False, False, True, True]
    assert table["elevation"].between(40, 41.5).all()


def test_sun_below_the_horizon_is_reported_and_fails(config, monkeypatch, capsys):
    _load(monkeypatch, start=datetime(2021, 8, 12, 23, 30, tzinfo=timezone.utc))
    assert sun_cli.main([str(config)]) == 1
    out = capsys.readouterr().out
    assert "23:30:00 UTC" in out and "to fit          none" in out


def test_missing_atlas_is_reported_and_fails(config, tmp_path, monkeypatch, capsys):
    monkeypatch.setattr(solar_spectrum, "ATLAS_LOCATIONS", (tmp_path / "none.txt",))
    assert sun_cli.main([str(config)]) == 1
    assert "MISSING" in capsys.readouterr().out


def test_other_geometry_refused(config, monkeypatch):
    layer = LayerGeometry(pathlength=1.0, atm_temp=290.0, atm_pres=1000.0,
                          plume_temp=450.0, plume_pres=1000.0)
    monkeypatch.setattr(sun_check, "build_from_config", lambda c: {"geometry": layer})
    assert sun_cli.main([str(config)]) == 1


def test_config_not_found(tmp_path):
    assert sun_cli.main([str(tmp_path / "none.ini")]) == 1


def test_run_checks_the_atlas_before_the_results_folder(config, tmp_path, monkeypatch):
    monkeypatch.setattr(solar_spectrum, "ATLAS_LOCATIONS", (tmp_path / "none.txt",))
    geometry = SolarGeometry(obs_height=0.05, atm_path=Path("sas.atm"))
    import plumeIR.series.prepare as series_prepare
    import plumeIR.series.run as series_run
    monkeypatch.setattr(series_run, "require_rfm", lambda: None)
    monkeypatch.setattr(series_prepare, "read_config", lambda p: {})
    monkeypatch.setattr(series_prepare, "resolve_config_paths", lambda raw, base: raw)
    monkeypatch.setattr(series_prepare, "build_from_raw", lambda raw, base_dir: {
        "geometry": geometry, "retrieval": SimpleNamespace(update_params=False)})
    out = tmp_path / "results"
    with pytest.raises(ReferenceComputationError, match="Download"):
        cli.run(cli.build_parser().parse_args([str(config), "--output-dir", str(out)]))
    assert not out.exists()
