"""
Tests for the solar-occultation forward model.

Synthetic slant tables (no RFM) and, where the line shape is not under test,
an identity ILS.  A plane-parallel synthetic table has ``OD(x) = x·OD_vert``
at every node, so the expected spectra are exact.

Run with:  pytest test/test_forward_solar.py -v
"""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pytest

from plumeIR.forward.solar import SolarForwardModel
from plumeIR.config.objects import FitWindowConfig, GeometryType, SolarGeometry
from plumeIR.parameters.parameter import Parameter, ParameterKind, ParameterSet
from plumeIR.reference.gas_lut import GasLUT
from plumeIR.reference.reference import Reference
from plumeIR.reference.slant_table import SlantODTable, node_elevations

_WN = np.linspace(2000.0, 2200.0, 200)


# ---------------------------------------------------------------------------
# Fixtures
# ---------------------------------------------------------------------------

def _band(center: float, depth: float, width: float = 10.0) -> np.ndarray:
    return depth * np.exp(-((_WN - center) / width) ** 2)


def plane_table(gas: str, od_vert: np.ndarray, cont_vert: np.ndarray | None = None,
                vcd: float = 1e21, min_elev: float = 10.0) -> SlantODTable:
    """A plane-parallel table, ``OD(x) = x·OD_vert``, without RFM."""
    el = np.sort(node_elevations(min_elev, 8))[::-1]                  # 90° first
    x = 1.0 / np.sin(np.radians(el))
    return SlantODTable(
        gas=gas, slant_path="plane_parallel", wn=_WN, x=x, el_true=el,
        el_apparent=el.copy(), od=x[:, None] * od_vert,
        cont=None if cont_vert is None else x[:, None] * cont_vert,
        scd_prior=x * vcd, vcd_prior=vcd, h_obs=0.1)


_VERT = {"CO2": _band(2050.0, 0.6), "CH4": _band(2150.0, 0.4)}


def _solar_ref(atm_gases=("CO2", "CH4"), plume=()) -> Reference:
    tables = {g: plane_table(g, _VERT[g]) for g in atm_gases}
    gas_luts = {}
    for sp in plume:
        gas_luts[sp] = GasLUT(species=sp, wn=_WN,
                              temp_nodes=np.linspace(250, 320, 4),
                              od_table=np.tile(_band(2100.0, 0.5), (4, 1)),
                              ref_scd=1e17)
    return Reference(wn=_WN, gas_luts=gas_luts, geometry_type=GeometryType.SOLAR,
                     slant_tables=tables)


def _geom(**kw) -> SolarGeometry:
    base = dict(obs_height=0.5, atm_path=Path("/tmp/x.atm"), elev=45.0)
    base.update(kw)
    return SolarGeometry(**base)


def _window(atm=("CO2", "CH4"), plume=(), polydeg=0) -> FitWindowConfig:
    return FitWindowConfig(label="FIT0", wn_start=2000.0, wn_stop=2200.0,
                           atm_gases=atm, plume_gases=plume, plume_aero=(),
                           targets=atm, polydeg=polydeg)


class _Retr:
    apod_type = "NB medium"
    max_opd   = 1.8


def _params(atm=("CO2", "CH4"), plume=(), polydeg=0):
    plist = [Parameter(f"poly{i}", 1.0 if i == 0 else 0.0, True, (-10, 10),
                       ParameterKind.POLYNOMIAL) for i in range(polydeg + 1)]
    for g in atm:
        plist.append(Parameter(g, 1.0, True, (0, np.inf),
                               ParameterKind.GAS_ATM, ref_column=1e21))
    for sp in plume:
        plist.append(Parameter(sp, 1.0, True, (0, np.inf),
                               ParameterKind.GAS_PLUME, ref_column=1e17))
    plist.append(Parameter("fov", 0.02, False, (0.001, 0.2), ParameterKind.SPECTRAL))
    return ParameterSet(plist)


def _sec(el: float) -> float:
    return 1.0 / np.sin(np.radians(el))


@pytest.fixture
def no_ils(monkeypatch):
    monkeypatch.setattr(SolarForwardModel, "_make_kernel",
                        lambda self, p: np.array([1.0]))


# =============================================================================
# Construction
# =============================================================================

class TestConstruction:

    def test_requires_atm_or_plume(self):
        ref = Reference(wn=_WN, geometry_type=GeometryType.SOLAR)
        with pytest.raises(ValueError, match="ambient or plume"):
            SolarForwardModel(ref, _params(atm=()), _geom(), _Retr(),
                              _window(atm=()), _WN, elevation=45.0)

    def test_requires_a_table_per_gas(self):
        ref = _solar_ref(atm_gases=("CO2",))
        with pytest.raises(ValueError, match="no slant table"):
            SolarForwardModel(ref, _params(), _geom(), _Retr(), _window(), _WN,
                              elevation=45.0)

    def test_elevation_outside_table_raises(self):
        with pytest.raises(ValueError, match="never extrapolated"):
            SolarForwardModel(_solar_ref(), _params(), _geom(), _Retr(), _window(),
                              _WN, elevation=5.0)


# =============================================================================
# Transmittance at an elevation
# =============================================================================

class TestTransmittance:

    def _build(self, elevation=90.0):
        fm = SolarForwardModel(_solar_ref(), _params(), _geom(), _Retr(), _window(),
                               _WN, elevation=elevation)
        return fm, fm.params

    def test_vertical_transmittance(self):
        fm, params = self._build(90.0)
        F = fm.model_highres(params.p0_vector())
        assert np.allclose(F, np.exp(-(_VERT["CO2"] + _VERT["CH4"])), rtol=1e-9)

    def test_lower_sun_absorbs_more(self):
        fm1, p = self._build(90.0)
        fm2, _ = self._build(30.0)
        F1, F2 = fm1.model_highres(p.p0_vector()), fm2.model_highres(p.p0_vector())
        assert np.all(F2 <= F1 + 1e-12)
        i = np.argmin(np.abs(_WN - 2050.0))
        assert F2[i] < F1[i] - 0.05

    @pytest.mark.parametrize("elevation", [60.0, 33.3, 17.5, 10.2])
    def test_plane_table_is_exact_between_nodes(self, elevation):
        """Off-node elevations: quadratic interpolation is exact for x·OD."""
        fm, p = self._build(elevation)
        F = fm.model_highres(p.p0_vector())
        expected = np.exp(-_sec(elevation) * (_VERT["CO2"] + _VERT["CH4"]))
        assert np.allclose(F, expected, rtol=1e-9)

    def test_column_scaling(self):
        fm, params = self._build(40.0)
        p0 = params.p0_vector().copy()
        p0[params.varied_names().index("CO2")] = 2.0
        F = fm.model_highres(p0)
        expected = np.exp(-_sec(40.0) * (2.0 * _VERT["CO2"] + _VERT["CH4"]))
        assert np.allclose(F, expected, rtol=1e-9)

    def test_polynomial_continuum(self):
        fm, params = self._build()
        p0 = params.p0_vector().copy()
        p0[params.varied_names().index("poly0")] = 0.8
        F = fm.model_highres(p0)
        assert np.allclose(F, 0.8 * np.exp(-(_VERT["CO2"] + _VERT["CH4"])), rtol=1e-9)

    def test_slant_query_kept(self):
        fm, _ = self._build(40.0)
        assert fm.slant["CO2"].airmass == pytest.approx(_sec(40.0), rel=1e-12)


# =============================================================================
# H2O self-continuum: quadratic column scaling  OD(s) = s·od + (s²−s)·B
# =============================================================================

class TestContinuumScaling:
    """The self-continuum scales as column²; the forward applies the table's B."""

    A = _band(2050.0, 0.5)                    # lines + foreign continuum
    B = 0.2 * np.ones_like(_WN)               # self-continuum baseline

    def _build(self, cont: bool = True, elevation: float = 90.0):
        table = plane_table("H2O", self.A + self.B, self.B if cont else None, vcd=1e22)
        ref = Reference(wn=_WN, geometry_type=GeometryType.SOLAR,
                        slant_tables={"H2O": table})
        return SolarForwardModel(ref, _params(atm=("H2O",)), _geom(), _Retr(),
                                 _window(atm=("H2O",)), _WN, elevation=elevation)

    def _at(self, fm, s):
        p0 = fm.params.p0_vector().copy()
        p0[fm.params.varied_names().index("H2O")] = s
        return fm.model_highres(p0)

    def test_apriori_exact(self):
        fm = self._build()
        assert np.allclose(self._at(fm, 1.0), np.exp(-(self.A + self.B)), rtol=1e-9)

    @pytest.mark.parametrize("s", [0.5, 1.7, 2.3])
    def test_quadratic_continuum(self, s):
        fm = self._build()
        assert np.allclose(self._at(fm, s), np.exp(-(s * self.A + s * s * self.B)),
                           rtol=1e-9)

    def test_slant_multiplies_quadratic(self):
        fm = self._build(elevation=30.0)
        m = _sec(30.0)
        assert np.allclose(self._at(fm, 1.5),
                           np.exp(-m * (1.5 * self.A + 1.5 ** 2 * self.B)), rtol=1e-9)

    def test_no_cont_component_is_linear(self):
        fm = self._build(cont=False)
        assert np.allclose(self._at(fm, 2.0), np.exp(-2.0 * (self.A + self.B)), rtol=1e-9)


# =============================================================================
# Plume: a slant column, not scaled by the elevation
# =============================================================================

class TestPlume:

    def test_plume_is_not_airmass_scaled(self):
        """The plume table is the line-of-sight OD."""
        ref = _solar_ref(plume=("SO2",))
        params = _params(plume=("SO2",))
        fm = SolarForwardModel(ref, params, _geom(plume_height=3.0, plume_temp=280.0),
                               _Retr(), _window(plume=("SO2",)), _WN, elevation=30.0)
        F = fm.model_highres(params.p0_vector())
        OD = _sec(30.0) * (_VERT["CO2"] + _VERT["CH4"]) + _band(2100, 0.5)
        assert np.allclose(F, np.exp(-OD), rtol=1e-9)

    def test_plume_needs_a_temperature(self):
        ref = _solar_ref(plume=("SO2",))
        with pytest.raises(ValueError, match="plume temperature"):
            SolarForwardModel(ref, _params(plume=("SO2",)), _geom(), _Retr(),
                              _window(plume=("SO2",)), _WN, elevation=30.0)

    def test_reference_plume_temperature_used(self):
        ref = _solar_ref(plume=("SO2",))
        ref = Reference(wn=ref.wn, gas_luts=ref.gas_luts, geometry_type=GeometryType.SOLAR,
                        slant_tables=ref.slant_tables, plume_temp=285.0)
        fm = SolarForwardModel(ref, _params(plume=("SO2",)), _geom(), _Retr(),
                               _window(plume=("SO2",)), _WN, elevation=30.0)
        assert fm._plume_temp == 285.0


# =============================================================================
# Callable
# =============================================================================

class TestCallable:

    def test_callable_matches_highres(self, no_ils):
        fm = SolarForwardModel(_solar_ref(), _params(), _geom(), _Retr(), _window(),
                               _WN, elevation=42.0)
        model = fm(fm.params.p0_vector())
        assert np.allclose(model, fm.model_highres(fm.params.p0_vector()), atol=1e-6)

    def test_synthetic_roundtrip(self, no_ils):
        from scipy.optimize import curve_fit
        params = _params()
        fm = SolarForwardModel(_solar_ref(), params, _geom(), _Retr(), _window(),
                               _WN, elevation=33.7)
        truth = np.array([1.02, 1.5, 0.7])   # poly0, CO2, CH4 scalings
        y = fm(truth)
        popt, _ = curve_fit(fm.curve_fit_callable(), _WN, y, p0=[1.0, 1.0, 1.0])
        assert np.allclose(popt, truth, rtol=1e-4)


# =============================================================================
# Column references: scd, vcd, airmass
# =============================================================================

class TestColumnReferences:

    def _fm(self, elevation=30.0, sigma=0.1, **geom):
        ref = _solar_ref(plume=("SO2",))
        params = _params(plume=("SO2",))
        return SolarForwardModel(ref, params, _geom(plume_temp=280.0, **geom), _Retr(),
                                 _window(plume=("SO2",)), _WN, elevation=elevation,
                                 sigma_elev=sigma)

    def test_ambient_from_the_table(self):
        refs = self._fm().column_references()
        r = refs["CO2"]
        assert r.vcd_ref == pytest.approx(1e21)
        assert r.scd_ref == pytest.approx(_sec(30.0) * 1e21, rel=1e-12)
        assert r.airmass == pytest.approx(_sec(30.0), rel=1e-12)
        # plane table: d ln(1/sin e)/de = cot(e), per degree
        cot = 1.0 / np.tan(np.radians(30.0))
        assert r.airmass_sys == pytest.approx(cot * np.radians(1.0) * 0.1, rel=1e-3)

    def test_plume_slant_ref_column(self):
        r = self._fm().column_references()["SO2"]
        assert r.scd_ref == 1e17
        assert r.vcd_ref == pytest.approx(1e17 * np.sin(np.radians(30.0)), rel=1e-12)
        cot = 1.0 / np.tan(np.radians(30.0))
        assert r.airmass_sys == pytest.approx(cot * np.radians(0.1), rel=1e-12)

    def test_plume_local_elevation_above_observer(self):
        """A plume above the observer sees the ray slightly steeper (curvature)."""
        fm = self._fm(elevation=20.0, plume_height=5.5)        # obs_height 0.5
        el = fm.plume_local_elevation()
        expected = np.degrees(np.arccos(6371.5 * np.cos(np.radians(20.0)) / 6376.5))
        assert el == pytest.approx(expected, rel=1e-12)
        assert 20.0 < el < 20.2

    def test_no_sigma_no_systematic(self):
        refs = self._fm(sigma=0.0).column_references()
        assert all(r.airmass_sys == 0.0 for r in refs.values())
