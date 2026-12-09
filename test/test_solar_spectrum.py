"""
Tests for the solar line spectrum: the reader,
the cell average onto the model grid, locating the atlas, the forward
model's use of it and the ``solar_strength`` parameter.

Run with:  pytest test/test_solar_spectrum.py -v
"""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pytest

from plumeIR.config.builder import build_from_config
from plumeIR.exceptions import ReferenceComputationError
from plumeIR.forward.solar import SolarForwardModel
from plumeIR.parameters.parameter import Parameter, ParameterKind, ParameterSet
from plumeIR.reference import solar_spectrum
from plumeIR.reference.solar_spectrum import (read_solar_spectrum,
                                              solar_transmittance_on_grid)
from plumeIR.standards import SOLAR_STRENGTH_BOUNDS

from test_forward_solar import _VERT, _WN, _Retr, _geom, _params, _solar_ref, _window


# =============================================================================
# Reader
# =============================================================================

class TestRead:

    def test_comma_and_whitespace_with_header(self, tmp_path):
        f = tmp_path / "sun.txt"
        f.write_text("# ACE-like atlas\nwavenumber, transmittance\n"
                     "700.000, 1.0\n700.005  0.98\n700.010,0.99\n")
        wn, t = read_solar_spectrum(f)
        assert np.allclose(wn, [700.0, 700.005, 700.01])
        assert np.allclose(t, [1.0, 0.98, 0.99])

    def test_not_increasing_raises(self, tmp_path):
        f = tmp_path / "sun.txt"
        f.write_text("700.0 1.0\n699.0 1.0\n")
        with pytest.raises(ReferenceComputationError, match="increase"):
            read_solar_spectrum(f)

    def test_radiance_is_not_a_transmittance(self, tmp_path):
        f = tmp_path / "sun.txt"
        f.write_text("700.0 120.0\n701.0 118.0\n")
        with pytest.raises(ReferenceComputationError, match="normalised"):
            read_solar_spectrum(f)

    def test_too_few_rows(self, tmp_path):
        f = tmp_path / "sun.txt"
        f.write_text("header only\n")
        with pytest.raises(ReferenceComputationError, match="fewer than two"):
            read_solar_spectrum(f)

    def test_missing_file(self, tmp_path):
        with pytest.raises(ReferenceComputationError):
            read_solar_spectrum(tmp_path / "absent.txt")


# =============================================================================
# Cell average onto the model grid
# =============================================================================

class TestOnGrid:

    def test_flat_stays_flat(self):
        wn = np.linspace(1990.0, 2210.0, 44001)
        out = solar_transmittance_on_grid(wn, np.full(wn.size, 0.97), _WN)
        assert np.allclose(out, 0.97, rtol=1e-12)

    def test_linear_is_exact(self):
        # A cell average of a linear function is its value at the centre.
        wn = np.linspace(1990.0, 2210.0, 3001)
        t = 0.9 + 1e-4 * (wn - 2000.0)
        out = solar_transmittance_on_grid(wn, t, _WN)
        assert np.allclose(out, 0.9 + 1e-4 * (_WN - 2000.0), rtol=1e-12)

    def test_keeps_equivalent_width_of_a_narrow_line(self):
        # A line narrower than the model spacing: point sampling misses or
        # overstates it, the cell average keeps its area.
        wn = np.arange(1990.0, 2210.0, 0.001)
        depth = 0.3 * np.exp(-0.5 * ((wn - 2100.013) / 0.004) ** 2)
        grid = np.arange(2000.0, 2200.0, 0.04)
        out = solar_transmittance_on_grid(wn, 1.0 - depth, grid)
        ew_atlas = np.trapezoid(depth, wn)
        ew_grid = np.sum(1.0 - out) * 0.04
        assert ew_grid == pytest.approx(ew_atlas, rel=1e-6)

    def test_not_covering_raises(self):
        wn = np.linspace(2010.0, 2300.0, 100)
        with pytest.raises(ReferenceComputationError, match="model_padding"):
            solar_transmittance_on_grid(wn, np.ones(wn.size), _WN)


# =============================================================================
# Forward model
# =============================================================================

def _with_sun(solar: np.ndarray):
    ref = _solar_ref()
    ref.solar_transmittance = solar
    return ref


def _params_strength(value: float, vary: bool) -> ParameterSet:
    base = list(_params())
    base.append(Parameter("solar_strength", value, vary, SOLAR_STRENGTH_BOUNDS,
                          ParameterKind.SPECTRAL))
    return ParameterSet(base)


_SUN = 1.0 - 0.2 * np.exp(-((_WN - 2120.0) / 2.0) ** 2)
_TELLURIC = np.exp(-(_VERT["CO2"] + _VERT["CH4"]))


class TestForward:

    def test_multiplies_the_transmittance(self):
        fm = SolarForwardModel(_with_sun(_SUN), _params(), _geom(), _Retr(),
                               _window(), _WN, elevation=90.0)
        F = fm.model_highres(fm.params.p0_vector())
        assert np.allclose(F, _SUN * _TELLURIC, rtol=1e-9)

    def test_no_spectrum_no_change(self):
        fm = SolarForwardModel(_solar_ref(), _params(), _geom(), _Retr(),
                               _window(), _WN, elevation=90.0)
        assert np.allclose(fm.model_highres(fm.params.p0_vector()), _TELLURIC,
                           rtol=1e-9)

    @pytest.mark.parametrize("strength", [0.0, 0.81, 2.0])
    def test_strength_scales_the_solar_optical_depth(self, strength):
        fm = SolarForwardModel(_with_sun(_SUN), _params_strength(strength, False),
                               _geom(), _Retr(), _window(), _WN, elevation=90.0)
        F = fm.model_highres(fm.params.p0_vector())
        assert np.allclose(F, _SUN ** strength * _TELLURIC, rtol=1e-9)

    def test_fitted_strength_is_varied(self):
        ps = _params_strength(0.8, True)
        fm = SolarForwardModel(_with_sun(_SUN), ps, _geom(), _Retr(), _window(),
                               _WN, elevation=90.0)
        p = fm.params.p0_vector().copy()
        p[fm.params.varied_names().index("solar_strength")] = 0.5
        assert np.allclose(fm.model_highres(p), _SUN ** 0.5 * _TELLURIC, rtol=1e-9)


# =============================================================================
# Config and parameter set
# =============================================================================

def _config(tmp_path: Path, geom: str = "") -> Path:
    atm = tmp_path / "x.atm"
    atm.write_text("! dummy\n")
    path = tmp_path / "solar.ini"
    path.write_text(f"""
*DATA
data_dir   : {tmp_path}
utc_offset : 0

*MODEL
*GEOMETRY
type       : solar
obs_height : 0.05
atm_path   : {atm}
lat        : 63.86
lon        : -22.32
{geom}

*RETRIEVAL

*FIT0
fit         : True
fit_window  : 2465, 2540
atm_gases   : N2O
plume_gases : None
plume_aero  : None
targets     : N2O
polydeg     : 2
""")
    return path


class TestConfig:

    def test_strength_always_present_and_fitted(self, tmp_path):
        ps = build_from_config(_config(tmp_path))["params"][0]
        p = ps["solar_strength"]
        assert (p.vary, p.value, p.bounds) == (True, 1.0, SOLAR_STRENGTH_BOUNDS)

    def test_start_value(self, tmp_path):
        ps = build_from_config(_config(tmp_path, "solar_strength : 0.81"))["params"][0]
        assert (ps["solar_strength"].vary, ps["solar_strength"].value) == (True, 0.81)

    def test_held_strength(self, tmp_path):
        ps = build_from_config(_config(
            tmp_path, "fit_solar_strength : False\nsolar_strength : 0.81"))["params"][0]
        assert (ps["solar_strength"].vary, ps["solar_strength"].value) == (False, 0.81)

    def test_no_file_key(self):
        from plumeIR.config.keys import KEYS
        assert ("GEOMETRY", "solar_spectrum") not in KEYS


# =============================================================================
# Locating the atlas (no config key)
# =============================================================================

class TestLocate:

    def test_first_existing_location(self, tmp_path, monkeypatch):
        a, b = tmp_path / "bundled.txt", tmp_path / "user.txt"
        b.write_text("2400 1.0\n2600 1.0\n")
        monkeypatch.setattr(solar_spectrum, "ATLAS_LOCATIONS", (a, b))
        assert solar_spectrum.locate_solar_spectrum() == b
        a.write_text("2400 1.0\n2600 1.0\n")
        assert solar_spectrum.locate_solar_spectrum() == a

    def test_missing_raises_with_instructions(self, tmp_path, monkeypatch):
        monkeypatch.setattr(solar_spectrum, "ATLAS_LOCATIONS", (tmp_path / "none.txt",))
        with pytest.raises(ReferenceComputationError,
                           match="required for every solar fit.*Download"):
            solar_spectrum.locate_solar_spectrum()

    def test_summary_lines(self, tmp_path, monkeypatch):
        f = tmp_path / "atlas.txt"
        f.write_text("2400 1.0\n2600 1.0\n")
        monkeypatch.setattr(solar_spectrum, "ATLAS_LOCATIONS", (f,))
        lines = solar_spectrum.summary_lines()
        assert str(f) in lines[0]
        assert solar_spectrum.atlas_digest(f) in lines[1] and len(lines[1].split()[-1]) == 64
        assert "JQSRT 111, 521-528" in lines[2]

    def test_summary_when_missing(self, tmp_path, monkeypatch):
        monkeypatch.setattr(solar_spectrum, "ATLAS_LOCATIONS", (tmp_path / "none.txt",))
        assert "not found" in solar_spectrum.summary_lines()[0]

    def test_digest_follows_content(self, tmp_path):
        f = tmp_path / "atlas.txt"
        f.write_text("2400 1.0\n2600 1.0\n")
        d1 = solar_spectrum.atlas_digest(f)
        f.write_text("2400 1.0\n2600 0.9\n")
        assert solar_spectrum.atlas_digest(f) != d1
