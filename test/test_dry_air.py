"""
The dry-air column above the observer and Xgas
(plumeIR.atmosphere.column, ResultsTable Xgas columns).

Run with:  pytest test/test_dry_air.py -v
"""

from __future__ import annotations

from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest

from plumeIR.atmosphere import profile as P
from plumeIR.atmosphere.column import DryAirColumn, dry_air_column
from plumeIR.config.objects import FitWindowConfig
from plumeIR.exceptions import PlumeIRError
from plumeIR.parameters.parameter import Parameter, ParameterKind, ParameterSet
from plumeIR.retrieval import FitResult, ResultsTable
from plumeIR.retrieval.results import ColumnReference, xgas_column

from test_atmosphere import _clim

_DUMMY = np.array([1.0, 1.0])


def _profile(tmp_path: Path, h2o_scale: float = 1.0) -> Path:
    c = _clim()
    c["H2O"] = c["H2O"] * h2o_scale
    # Heights rebuilt with the scaled H2O, so the profile stays hydrostatic.
    c["HGT"] = P.hypsometric_heights(c["PRE"], c["TEM"], c["H2O"], 45.0, 0, 0.0)
    return P.write_profile(c, tmp_path, [f"test profile, H2O x{h2o_scale}"])


# =============================================================================
# The dry-air column
# =============================================================================

class TestDryAirColumn:

    @pytest.mark.parametrize("h2o_scale", [0.0, 1.0, 3.0])
    def test_pressure_form_equals_density_integral(self, tmp_path, h2o_scale):
        # P/(g·m_dry) − C_H2O·m_H2O/m_dry is the dry-air number density
        # integral for a hydrostatic profile, whatever its humidity.
        d = dry_air_column(_profile(tmp_path, h2o_scale), 0.0, 45.0)
        assert d.dry(d.h2o_prior) == pytest.approx(d.profile_dry, rel=5e-4)

    def test_profile_pressure_and_source(self, tmp_path):
        d = dry_air_column(_profile(tmp_path), 0.0, 45.0)
        assert d.p_source == "profile" and d.p_obs == pytest.approx(1013.0, rel=1e-9)

    def test_obs_pres_scales_the_air_column(self, tmp_path):
        path = _profile(tmp_path)
        a = dry_air_column(path, 0.0, 45.0)
        b = dry_air_column(path, 0.0, 45.0, obs_pres=1003.0)
        assert b.p_source == "obs_pres" and b.p_obs == 1003.0
        assert b.air_column / a.air_column == pytest.approx(1003.0 / 1013.0, rel=1e-12)
        assert b.h2o_prior == a.h2o_prior and b.g_mean == a.g_mean

    def test_gravity_follows_latitude(self, tmp_path):
        path = _profile(tmp_path)
        eq, pole = dry_air_column(path, 0.0, 0.0), dry_air_column(path, 0.0, 90.0)
        assert eq.g_mean < pole.g_mean
        # Mass-weighted gravity sits below the surface value (it falls with height).
        assert eq.g_mean < float(P.normal_gravity(0.0, 0.0))
        assert pole.air_column / eq.air_column == pytest.approx(eq.g_mean / pole.g_mean)

    def test_higher_observer_less_air(self, tmp_path):
        path = _profile(tmp_path)
        low, high = dry_air_column(path, 0.0, 45.0), dry_air_column(path, 2.0, 45.0)
        assert high.p_obs < low.p_obs and high.air_column < low.air_column
        assert high.dry(high.h2o_prior) == pytest.approx(high.profile_dry, rel=5e-4)

    def test_dry_subtracts_water_by_mass(self):
        d = DryAirColumn(p_obs=1000.0, p_source="profile", g_mean=9.8,
                         air_column=2.1e25, h2o_prior=5e22, profile_dry=0.0)
        assert d.dry(1e23) == pytest.approx(2.1e25 - 1e23 * P.M_H2O / P.M_DRY)

    def test_observer_outside_profile(self, tmp_path):
        with pytest.raises(PlumeIRError, match="outside the profile"):
            dry_air_column(_profile(tmp_path), 70.0, 45.0)

    def test_no_h2o(self, tmp_path):
        c = _clim()
        del c["H2O"]
        path = P.write_profile(c, tmp_path, ["no water"])
        with pytest.raises(PlumeIRError, match="no H2O"):
            dry_air_column(path, 0.0, 45.0)

    def test_summary_lines(self, tmp_path):
        lines = dry_air_column(_profile(tmp_path), 0.0, 45.0, obs_pres=1000.0).summary_lines()
        assert "P_obs 1000.00 hPa (obs_pres)" in lines[0]


# =============================================================================
# Xgas in the results table
# =============================================================================

_DRY = DryAirColumn(p_obs=1000.0, p_source="profile", g_mean=9.8,
                    air_column=2.1e25, h2o_prior=5e22, profile_dry=0.0)


def _window(atm_gases: tuple, plume_gases: tuple = (), targets: tuple = ("N2O",)):
    return {"FIT0": FitWindowConfig(label="FIT0", wn_start=2540.0, wn_stop=2600.0,
                                    atm_gases=atm_gases, plume_gases=plume_gases,
                                    plume_aero=(), targets=targets, polydeg=0)}


def _fit(values: dict, errors: dict, refs: dict | None) -> FitResult:
    fr = FitResult(success=True, method="nlls", varied_names=tuple(values),
                   values=values, perror=errors, covariance=None, wn=_DUMMY,
                   measured=_DUMMY, model=_DUMMY, rmse=0.01, nfev=10, message="ok",
                   window_label="FIT0", spectrum_id="t0")
    return replace(fr, column_refs=refs)


def _pset(names_kinds: list[tuple[str, ParameterKind]]) -> dict:
    return {"FIT0": ParameterSet([Parameter(n, 1.0, True, (0, np.inf), k, ref_column=1.0)
                                  for n, k in names_kinds])}


def _ref(vcd: float) -> ColumnReference:
    return ColumnReference(scd_ref=1.5 * vcd, vcd_ref=vcd, airmass=1.5, airmass_sys=0.0)


class TestXgas:

    def test_uses_the_window_h2o(self):
        fr = _fit({"N2O": 1.1, "H2O": 0.8}, {"N2O": 0.02, "H2O": 0.01},
                  {"N2O": _ref(6.5e18), "H2O": _ref(6e22)})
        t = ResultsTable.from_fits(
            [fr], _window(("N2O", "H2O")),
            _pset([("N2O", ParameterKind.GAS_ATM), ("H2O", ParameterKind.GAS_ATM)]),
            dry_air=_DRY)
        df = t.to_dataframe().set_index("parameter")
        dry = _DRY.dry(0.8 * 6e22)
        assert df.loc["N2O", "dry_air"] == pytest.approx(dry)
        assert df.loc["N2O", "xgas_ppm"] == pytest.approx(1e6 * 1.1 * 6.5e18 / dry)
        assert df.loc["N2O", "xgas_ppm_error"] == pytest.approx(1e6 * 0.02 * 6.5e18 / dry)
        assert df.loc["H2O", "xgas_ppm"] == pytest.approx(1e6 * 0.8 * 6e22 / dry)

    def test_profile_h2o_without_h2o_in_window(self):
        fr = _fit({"N2O": 1.0}, {"N2O": 0.02}, {"N2O": _ref(6.5e18)})
        t = ResultsTable.from_fits([fr], _window(("N2O",)),
                                   _pset([("N2O", ParameterKind.GAS_ATM)]), dry_air=_DRY)
        assert t.to_dataframe().dry_air.iloc[0] == pytest.approx(_DRY.dry(_DRY.h2o_prior))

    def test_dual_ambient_h2o_name(self):
        # H2O in both roles: the ambient part is H2O_atm, and only it is H2O
        # in the dry-air column; the plume part gets no Xgas.
        fr = _fit({"N2O": 1.0, "H2O_atm": 0.5, "H2O": 3.0},
                  {"N2O": 0.02, "H2O_atm": 0.01, "H2O": 0.1},
                  {"N2O": _ref(6.5e18), "H2O_atm": _ref(6e22), "H2O": _ref(1e20)})
        t = ResultsTable.from_fits(
            [fr], _window(("N2O", "H2O"), plume_gases=("H2O",)),
            _pset([("N2O", ParameterKind.GAS_ATM), ("H2O_atm", ParameterKind.GAS_ATM),
                   ("H2O", ParameterKind.GAS_PLUME)]), dry_air=_DRY)
        df = t.to_dataframe().set_index("parameter")
        assert df.loc["N2O", "dry_air"] == pytest.approx(_DRY.dry(0.5 * 6e22))
        assert np.isnan(df.loc["H2O", "xgas_ppm"])

    def test_plume_gas_has_no_xgas(self):
        fr = _fit({"N2O": 1.0, "SO2": 20.0}, {"N2O": 0.02, "SO2": 1.0},
                  {"N2O": _ref(6.5e18), "SO2": _ref(1e17)})
        t = ResultsTable.from_fits(
            [fr], _window(("N2O",), plume_gases=("SO2",)),
            _pset([("N2O", ParameterKind.GAS_ATM), ("SO2", ParameterKind.GAS_PLUME)]),
            dry_air=_DRY)
        df = t.to_dataframe().set_index("parameter")
        assert np.isnan(df.loc["SO2", "xgas_ppm"]) and np.isfinite(df.loc["N2O", "xgas_ppm"])

    def test_without_dry_air_or_refs_nan(self):
        pset = _pset([("N2O", ParameterKind.GAS_ATM)])
        with_refs = _fit({"N2O": 1.0}, {"N2O": 0.02}, {"N2O": _ref(6.5e18)})
        no_refs = _fit({"N2O": 1.0}, {"N2O": 0.02}, None)
        a = ResultsTable.from_fits([with_refs], _window(("N2O",)), pset).to_dataframe()
        b = ResultsTable.from_fits([no_refs], _window(("N2O",)), pset,
                                   dry_air=_DRY).to_dataframe()
        assert a.xgas_ppm.isna().all() and b.xgas_ppm.isna().all() and b.dry_air.isna().all()

    def test_wide_columns_for_targets(self):
        fr = _fit({"N2O": 1.1, "H2O": 0.8}, {"N2O": 0.02, "H2O": 0.01},
                  {"N2O": _ref(6.5e18), "H2O": _ref(6e22)})
        t = ResultsTable.from_fits(
            [fr], _window(("N2O", "H2O")),
            _pset([("N2O", ParameterKind.GAS_ATM), ("H2O", ParameterKind.GAS_ATM)]),
            dry_air=_DRY)
        x = t.xgas()
        assert list(x.columns) == ["XN2O_ppm", "XN2O_ppm_err"]     # H2O is no target
        assert x.loc["t0", "XN2O_ppm"] == pytest.approx(
            t.to_dataframe().set_index("parameter").loc["N2O", "xgas_ppm"])

    def test_round_trip(self, tmp_path):
        fr = _fit({"N2O": 1.1}, {"N2O": 0.02}, {"N2O": _ref(6.5e18)})
        t = ResultsTable.from_fits([fr], _window(("N2O",)),
                                   _pset([("N2O", ParameterKind.GAS_ATM)]), dry_air=_DRY)
        t.to_csv(tmp_path / "r.csv")
        loaded = ResultsTable.from_csv(tmp_path / "r.csv")
        a, b = loaded.xgas(), t.xgas()
        assert list(a.columns) == list(b.columns) and np.allclose(a.to_numpy(), b.to_numpy(), rtol=1e-12)

    def test_column_name(self):
        assert xgas_column("CH4") == "XCH4_ppm" and xgas_column("CO2_atm") == "XCO2_ppm"
