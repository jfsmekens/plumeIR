"""
Tests for the solar slant optical-depth tables.

Interpolation and query rules on synthetic tables (no RFM); a small real
build when RFM is installed.  The interpolation error against direct RFM runs
was measured separately (``slant_table.DEFAULT_NODE_COUNT``).

Run with:  pytest test/test_slant_table.py -v
"""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pytest

from plumeIR.reference.slant_table import (
    NODE_MARGIN_DEG, SlantODTable, node_elevations,
)

_WN = np.linspace(2690.0, 2700.0, 11)


def _table(f, bend=lambda e: 0.0 * e, n: int = 8) -> SlantODTable:
    """Synthetic table with OD rows ``f(x)·1`` and bending ``bend(el)``."""
    el = node_elevations(10.0, n)                       # 90° first, descending
    x = 1.0 / np.sin(np.radians(el))
    od = np.outer(f(x), np.ones(_WN.size))
    return SlantODTable(gas="CH4", slant_path="ray_traced", wn=_WN, x=x, el_true=el,
                        el_apparent=el + bend(el), od=od, cont=None,
                        scd_prior=1e19 * f(x), vcd_prior=1e19 * f(np.array([1.0]))[0],
                        h_obs=0.1)


class TestNodes:

    def test_first_node_vertical_and_uniform_in_x(self):
        el = node_elevations(10.0, 16)
        assert el[0] == 90.0 and el.size == 16
        x = 1.0 / np.sin(np.radians(el))
        assert np.allclose(np.diff(x), np.diff(x)[0])
        assert el[-1] == pytest.approx(10.0 - NODE_MARGIN_DEG)

    def test_margin_must_fit(self):
        with pytest.raises(ValueError, match="margin"):
            node_elevations(0.4)

    def test_at_least_three(self):
        with pytest.raises(ValueError, match="3 nodes"):
            node_elevations(10.0, 2)


class TestQuery:

    @pytest.mark.parametrize("el", [90.0, 75.0, 40.0, 22.2, 12.0, 10.0])
    def test_quadratic_in_x_is_exact(self, el):
        f = lambda x: 0.3 + 0.7 * x - 0.02 * x * x
        t = _table(f)
        x = 1.0 / np.sin(np.radians(el))
        q = t.query(el)
        assert np.allclose(q.od, f(x), rtol=1e-12)
        assert q.scd_prior == pytest.approx(1e19 * f(x), rel=1e-12)
        assert q.airmass == pytest.approx(f(x) / f(1.0), rel=1e-12)

    def test_apparent_from_bending(self):
        """The bending is interpolated, not the elevation.

        Bending goes as cot(el) = sqrt(x² − 1), singular at the 90° node, so
        between the two highest nodes a quadratic in x is ~5% off (0.001° at
        40°): acceptable, the apparent elevation is reported, never fitted.
        Interpolating the elevation itself was 0.25° off there.
        """
        bend = lambda e: 0.0167 / np.tan(np.radians(e))      # ~ refraction law
        t = _table(lambda x: x, bend)
        q = t.query(40.0)
        assert q.elev_apparent - 40.0 == pytest.approx(bend(40.0), rel=6e-2)
        assert t.query(20.0).elev_apparent - 20.0 == pytest.approx(bend(20.0), rel=1e-2)

    def test_outside_raises(self):
        t = _table(lambda x: x)
        with pytest.raises(ValueError, match="never extrapolated"):
            t.query(9.0)
        with pytest.raises(ValueError, match="outside"):
            t.query(0.0)

    def test_continuum_interpolated(self):
        t = _table(lambda x: x)
        t = SlantODTable(**{**t.__dict__, "cont": 0.1 * t.od})
        assert np.allclose(t.query(30.0).cont, 0.1 * t.query(30.0).od)


@pytest.mark.skipif(not (Path.home() / "RFM" / "atm" / "mls.atm").exists(),
                    reason="RFM not installed")
class TestRealBuild:
    """A small RFM build: ray against plane, and the vertical node."""

    @pytest.fixture(scope="class")
    @classmethod
    def tables(cls):
        kw = dict(gas="CH4", atm_path=Path.home() / "RFM" / "atm" / "mls.atm",
                  h_obs=0.1, wn_start=2700.0, wn_stop=2705.0, nperwn=25.0,
                  nodes=node_elevations(10.0, 8))
        return (SlantODTable.compute(**kw),
                SlantODTable.compute(**kw, slant_path="plane_parallel"))

    def test_same_vertical(self, tables):
        ray, plane = tables
        assert np.allclose(ray.od[0], plane.od[0], rtol=1e-12)
        assert ray.vcd_prior == plane.vcd_prior

    def test_ray_true_below_apparent(self, tables):
        ray, _ = tables
        assert np.all(ray.el_true[1:] < ray.el_apparent[1:])
        assert ray.el_true[0] == pytest.approx(90.0, abs=1e-9)

    def test_curvature_lowers_airmass(self, tables):
        """At 20°: CH4 airmass ~0.9% below 1/sin."""
        ray, plane = tables
        ratio = ray.query(20.0).airmass / plane.query(20.0).airmass - 1.0
        assert -0.012 < ratio < -0.006


@pytest.mark.skipif(not (Path.home() / "RFM" / "atm" / "minor.atm").exists(),
                    reason="RFM not installed")
def test_mixed_case_gas_builds(tmp_path):
    """
    HCl builds from a profile rfmwrapper wrote, with and without the scaled run.

    Two rfmwrapper 0.7.0 issues worked around in ``slant_table._ray_run``: its
    gas lookup is case-sensitive against readAtm's upper-cased names (HCl
    "not found"), and re-writing a profile it wrote duplicates the level-count
    record (RFM F-NXTPRF).
    """
    import rfmwrapper as r
    atm = r.readAtm(str(Path.home() / "RFM" / "atm" / "sas.atm"))
    minor = r.readAtm(str(Path.home() / "RFM" / "atm" / "minor.atm"))
    atm["HCL"] = np.interp(np.ravel(atm["HGT"]), np.ravel(minor["HGT"]),
                           np.ravel(minor["HCL"]))
    path = tmp_path / "sas_hcl.atm"
    r.writeAtm(atm, str(path))
    t = SlantODTable.compute(gas="HCl", atm_path=path, h_obs=0.1, wn_start=2775.0,
                             wn_stop=2780.0, nperwn=25.0,
                             nodes=node_elevations(10.0, 4), continuum=False)
    assert t.vcd_prior > 0 and t.od.max() > 0
    t2 = SlantODTable.compute(gas="HCl", atm_path=path, h_obs=0.1, wn_start=2775.0,
                              wn_stop=2780.0, nperwn=25.0,
                              nodes=node_elevations(10.0, 4), continuum=True)
    assert t2.cont is not None                      # the scaled-profile run works too


# =============================================================================
# Caching and slicing (S2b-4)
# =============================================================================

class TestSlice:

    def test_exact_sub_window(self):
        t = _table(lambda x: x)
        wn = np.linspace(2690.0, 2700.0, 11)
        t = SlantODTable(**{**t.__dict__, "wn": wn,
                            "od": np.outer(t.x, wn), "cont": None})
        sub = t.slice_window(2692.0, 2696.0)
        assert np.array_equal(sub.wn, wn[2:7])
        assert np.array_equal(sub.od, t.od[:, 2:7])
        assert sub.vcd_prior == t.vcd_prior and np.array_equal(sub.scd_prior, t.scd_prior)

    def test_off_grid_refused(self):
        t = _table(lambda x: x)
        with pytest.raises(ValueError, match="refusing to interpolate"):
            t.slice_window(2692.5, 2696.0)

    def test_uncovered_refused(self):
        t = _table(lambda x: x)
        with pytest.raises(ValueError, match="no points"):
            t.slice_window(2800.0, 2810.0)


@pytest.mark.skipif(not (Path.home() / "RFM" / "atm" / "mls.atm").exists(),
                    reason="RFM not installed")
def test_cached_build_sliced_equals_direct(tmp_path, caplog):
    """
    A narrower window is cut from the cached wide build.  It equals a direct
    build to RFM's single-precision output (~1e-7 relative; exactly 0 on an
    HCl-window check).
    """
    import logging
    kw = dict(gas="CH4", atm_path=Path.home() / "RFM" / "atm" / "mls.atm", h_obs=0.1,
              nperwn=25.0, nodes=node_elevations(10.0, 4))
    SlantODTable.load_or_compute(tmp_path, wn_start=2700.0, wn_stop=2710.0, **kw)
    with caplog.at_level(logging.INFO, logger="plumeIR.reference.slant_table"):
        sliced = SlantODTable.load_or_compute(tmp_path, wn_start=2702.0, wn_stop=2706.0, **kw)
    assert "Sliced cached slant table" in caplog.text
    direct = SlantODTable.compute(wn_start=2702.0, wn_stop=2706.0, **kw)
    assert np.array_equal(sliced.wn.round(9), direct.wn.round(9))
    assert np.allclose(sliced.od, direct.od, rtol=1e-6, atol=0.0)
    assert len(list(tmp_path.glob("slant_CH4_*.pkl"))) == 1      # nothing new written
