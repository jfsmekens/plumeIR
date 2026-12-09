"""
Tests for plumeIR.ephemeris (solar position for the solar geometry).

Reference values are NREL SPA (pvlib 0.16.1) and astropy 8.0.3, both without
refraction, computed on 2026-11-23.  The
tolerance, 0.01° in elevation, covers the measured maximum difference
(0.0066°).  When pvlib or astropy is installed the
live comparisons run as well; neither is a plumeIR dependency.

Run with:  pytest test/test_ephemeris.py -v
"""

from __future__ import annotations

from datetime import datetime, timedelta, timezone

import numpy as np
import pytest

from plumeIR.ephemeris import (
    apparent_elevation,
    delta_t_seconds,
    refraction,
    solar_position,
    true_elevation,
)

EL_TOL = 0.01      # deg
AZ_TOL = 0.02      # deg, away from the zenith

#: (lat, lon, UTC time, el_SPA, az_SPA, el_astropy, az_astropy)
REFERENCE = [
    (63.8647, -22.3233, "2021-08-12T13:21:05", 40.87595, 175.77625, 40.87583, 175.77550),
    (63.8647, -22.3233, "2021-08-12T16:49:00", 30.65109, 237.59573, 30.65122, 237.59506),
    (78.2232, 15.6267, "2021-06-21T00:00:00", 12.04122, 14.23013, 12.04123, 14.22937),
    (-45.0, 170.5, "2021-12-21T23:30:00", 64.55187, 37.58659, 64.55158, 37.58765),
    (19.536, -155.576, "2035-10-05T22:00:00", 65.38805, 173.62662, 65.38792, 173.62386),
]


def _utc(iso: str) -> datetime:
    return datetime.fromisoformat(iso).replace(tzinfo=timezone.utc)


@pytest.mark.parametrize("lat, lon, iso, el_spa, az_spa, el_ap, az_ap", REFERENCE)
def test_against_reference_values(lat, lon, iso, el_spa, az_spa, el_ap, az_ap):
    pos = solar_position(_utc(iso), lat, lon)
    assert pos.elevation == pytest.approx(el_spa, abs=EL_TOL)
    assert pos.elevation == pytest.approx(el_ap, abs=EL_TOL)
    assert pos.azimuth == pytest.approx(az_spa, abs=AZ_TOL)
    assert pos.azimuth == pytest.approx(az_ap, abs=AZ_TOL)


class TestTimeInput:
    """UTC discipline: the acquisition computer's zone must be explicit."""

    def test_naive_datetime_refused(self):
        with pytest.raises(ValueError, match="no time zone"):
            solar_position(datetime(2021, 8, 12, 14, 21), 63.86, -22.32)

    def test_naive_datetime_in_a_list_refused(self):
        aware = datetime(2021, 8, 12, 13, 21, tzinfo=timezone.utc)
        with pytest.raises(ValueError, match="no time zone"):
            solar_position([aware, datetime(2021, 8, 12, 14, 21)], 63.86, -22.32)

    def test_other_zone_converted(self):
        """14:21 on a UTC+1 clock is 13:21 UTC."""
        bst = timezone(timedelta(hours=1))
        a = solar_position(datetime(2021, 8, 12, 14, 21, tzinfo=bst), 63.86, -22.32)
        b = solar_position(datetime(2021, 8, 12, 13, 21, tzinfo=timezone.utc), 63.86, -22.32)
        assert a.elevation == b.elevation and a.azimuth == b.azimuth

    def test_datetime64_taken_as_utc(self):
        t64 = np.array(["2021-08-12T13:21:05", "2021-08-12T16:49:00"], dtype="datetime64[s]")
        arr = solar_position(t64, 63.8647, -22.3233)
        lst = solar_position([_utc("2021-08-12T13:21:05"), _utc("2021-08-12T16:49:00")],
                             63.8647, -22.3233)
        np.testing.assert_allclose(arr.elevation, lst.elevation, rtol=0, atol=1e-12)

    def test_scalar_in_float_out(self):
        pos = solar_position(_utc("2021-08-12T13:21:05"), 63.8647, -22.3233)
        assert isinstance(pos.elevation, float) and isinstance(pos.semidiameter, float)

    def test_array_shape(self):
        ts = [_utc("2021-08-12T13:00:00") + timedelta(minutes=k) for k in range(7)]
        pos = solar_position(ts, 63.8647, -22.3233)
        assert pos.elevation.shape == (7,) and pos.azimuth.shape == (7,)

    def test_unsupported_type(self):
        with pytest.raises(TypeError):
            solar_position("2021-08-12T13:21:05", 63.86, -22.32)

    def test_bad_latitude(self):
        with pytest.raises(ValueError, match="latitude"):
            solar_position(_utc("2021-08-12T13:21:05"), 91.0, 0.0)


class TestPhysics:

    def test_noon_maximum_at_geldingadalir(self):
        """2021-08-12: the sun peaked at 40.93° near 13:34 UTC."""
        ts = [datetime(2021, 8, 12, tzinfo=timezone.utc) + timedelta(minutes=k)
              for k in range(1440)]
        pos = solar_position(ts, 63.8647, -22.3233)
        k = int(np.argmax(pos.elevation))
        assert pos.elevation[k] == pytest.approx(40.93, abs=0.01)
        assert abs((ts[k] - datetime(2021, 8, 12, 13, 34, tzinfo=timezone.utc))
                   .total_seconds()) <= 120
        assert pos.azimuth[k] == pytest.approx(180.0, abs=1.0)

    def test_semidiameter_and_distance(self):
        """Near aphelion (early July) the disk is smallest: ~15.73'."""
        pos = solar_position(_utc("2021-07-05T12:00:00"), 0.0, 0.0)
        assert pos.distance_au == pytest.approx(1.0167, abs=2e-4)
        assert pos.semidiameter * 60 == pytest.approx(15.73, abs=0.02)

    def test_delta_t_2021(self):
        """Espenak & Meeus polynomial: ~72 s in 2021 (observed 69.4 s)."""
        assert delta_t_seconds(2021.5) == pytest.approx(72.2, abs=0.5)


class TestRefraction:

    def test_horizon_refraction(self):
        """Bennett at apparent 0°: 34.5'."""
        assert refraction(0.0, apparent=True) * 60 == pytest.approx(34.5, abs=0.1)

    def test_round_trip(self):
        h = np.array([2.0, 5.0, 10.0, 20.0, 40.0, 80.0])
        back = true_elevation(apparent_elevation(h))
        np.testing.assert_allclose(back, h, rtol=0, atol=2e-3)

    def test_scales_with_density(self):
        r0 = refraction(10.0)
        assert refraction(10.0, pressure=505.0) == pytest.approx(r0 / 2, rel=1e-12)
        assert refraction(10.0, temperature=566.0) == pytest.approx(r0 / 2, rel=1e-12)

    def test_zero_below_horizon(self):
        assert refraction(-5.0) == 0.0


def test_live_pvlib():
    """Live comparison with NREL SPA over a day, when pvlib is installed."""
    pvlib = pytest.importorskip("pvlib")
    pd = pytest.importorskip("pandas")
    ts = [datetime(2021, 8, 12) + timedelta(minutes=10 * k) for k in range(144)]
    spa = pvlib.solarposition.spa_python(pd.DatetimeIndex(ts, tz="UTC"), 63.8647,
                                         -22.3233, altitude=0, pressure=0, temperature=0)
    pos = solar_position([t.replace(tzinfo=timezone.utc) for t in ts], 63.8647, -22.3233)
    el_spa = 90.0 - spa["zenith"].to_numpy()
    up = el_spa > 1.0
    assert np.abs(pos.elevation - el_spa)[up].max() < EL_TOL


def test_live_astropy():
    """Live comparison with astropy at one time, when astropy is installed."""
    pytest.importorskip("astropy")
    import astropy.units as u
    from astropy.coordinates import AltAz, EarthLocation, get_sun
    from astropy.time import Time
    t = Time("2021-08-12T13:21:05", scale="utc")
    loc = EarthLocation(lat=63.8647 * u.deg, lon=-22.3233 * u.deg, height=0 * u.m)
    sun = get_sun(t).transform_to(AltAz(obstime=t, location=loc, pressure=0))
    pos = solar_position(_utc("2021-08-12T13:21:05"), 63.8647, -22.3233)
    assert pos.elevation == pytest.approx(sun.alt.deg, abs=EL_TOL)
