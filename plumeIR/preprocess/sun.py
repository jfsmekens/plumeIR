"""
The sun as each solar-occultation spectrum saw it.

Per spectrum: the true elevation and azimuth of the sun's centre from
:mod:`plumeIR.ephemeris` at its UTC time, or the configured fixed ``elev``;
and the elevation's 1σ uncertainty, the ephemeris error and the pointing
error in quadrature.  Spectra below ``min_elev``, or that saw too little of
the sun (:mod:`plumeIR.preprocess.sun_fraction`), are dropped.

**Pointing.** The path follows the light, not the instrument: light from any
part of the solar disk inside the field reaches the detector, so the
effective source is the centre of the visible part of the disk.  With the
whole disk inside the field that is the sun's centre.  With manual tracking
the disk is often cut off by the field stop; the effective source then moves
by :func:`plumeIR.ephemeris.pointing_shift` in an unknown direction, so its
elevation component is taken as an uncertainty ``shift/√2``.

How much of the disk was seen is the **sun fraction**
(:mod:`plumeIR.preprocess.sun_fraction`).  It is measured for every tracking
mode (cloud dims an actively tracked sun too); only manual tracking turns it
into a pointing uncertainty.
"""

from __future__ import annotations

import logging
from collections.abc import Sequence
from dataclasses import replace

import numpy as np

from plumeIR.config.objects import SolarGeometry
from plumeIR.ephemeris import (
    EPHEMERIS_SIGMA,
    SunObservation,
    pointing_shift,
    solar_position,
)
from plumeIR.exceptions import PlumeIRError
from plumeIR.preprocess.sun_fraction import SunFractions
from plumeIR.spectra.spectrum import Spectrum

logger = logging.getLogger(__name__)

#: Mean solar semidiameter [deg] (959.63" at 1 au), for a fixed elevation
#: without a time.
_MEAN_SEMIDIAMETER = 959.63 / 3600.0


def observe_sun(
    spectra: Sequence[Spectrum],
    geometry: SolarGeometry,
    fractions: SunFractions,
) -> list[Spectrum]:
    """
    Attach a :class:`SunObservation` to every spectrum; drop those below
    ``min_elev`` or that ``fractions`` says to skip.

    Parameters
    ----------
    spectra : sequence of Spectrum
        With ``time_utc`` set (:func:`plumeIR.spectra.timing.assign_utc_times`)
        unless ``geometry.elev`` is fixed.
    geometry : SolarGeometry
    fractions : SunFractions
        :func:`plumeIR.preprocess.sun_fraction.measure_sun_fraction` of the
        same spectra.

    Returns
    -------
    list of Spectrum
        The spectra kept, each with ``sun`` set.

    Raises
    ------
    PlumeIRError
        If a spectrum has no UTC time and the elevation is not fixed, or if
        no spectrum is left.
    """
    n = len(spectra)
    fixed = geometry.elev is not None
    times = [s.time_utc for s in spectra]
    have_times = all(t is not None for t in times)

    if fixed:
        elev = np.full(n, float(geometry.elev))
        az = np.full(n, np.nan)
        eph_sigma = 0.0
        if have_times and geometry.lat is not None and geometry.lon is not None:
            semi = np.atleast_1d(solar_position(times, geometry.lat, geometry.lon).semidiameter)
        else:
            semi = np.full(n, _MEAN_SEMIDIAMETER)
        logger.warning("Solar elevation fixed at %.3f deg for every spectrum "
                       "(GEOMETRY.elev): the ephemeris is not used", geometry.elev)
    else:
        missing = [s.filename.name for s, t in zip(spectra, times) if t is None]
        if missing:
            raise PlumeIRError(
                f"{len(missing)} spectra have no UTC time (e.g. '{missing[0]}'): "
                f"the solar elevation needs it. Set *DATA utc_offset (the UTC "
                f"offset of the times in the files), or a fixed GEOMETRY.elev")
        pos = solar_position(times, geometry.lat, geometry.lon)
        elev = np.atleast_1d(pos.elevation)
        az = np.atleast_1d(pos.azimuth)
        semi = np.atleast_1d(pos.semidiameter)
        eph_sigma = EPHEMERIS_SIGMA

    nan = np.full(n, np.nan)
    by_range = {r: fractions.fraction.get(r, nan) for r in ("mir", "nir")}
    frac = fractions.best()
    if geometry.tracking == "manual":
        pointing = pointing_shift(frac, semi) / np.sqrt(2.0)
    else:
        pointing = np.full(n, float(geometry.pointing_error))
    sigma = np.hypot(eph_sigma, pointing)

    low_sun = elev < geometry.min_elev
    dim = ~low_sun & fractions.skip
    out: list[Spectrum] = []
    for i, s in enumerate(spectra):
        if low_sun[i] or dim[i]:
            continue
        sun = SunObservation(elevation=float(elev[i]), azimuth=float(az[i]),
                             semidiameter=float(semi[i]), sigma_elev=float(sigma[i]),
                             sun_fraction_mir=float(by_range["mir"][i]),
                             sun_fraction_nir=float(by_range["nir"][i]),
                             partial=bool(fractions.partial[i]),
                             below_min=bool(fractions.below_min[i]))
        out.append(replace(s, sun=sun))

    if low_sun.any():
        logger.warning("%d of %d spectra below min_elev %.1f deg skipped",
                       int(low_sun.sum()), n, geometry.min_elev)
    if dim.any():
        logger.warning("%d of %d spectra below min_sun_fraction %.2f (%s) skipped",
                       int(dim.sum()), n, fractions.min_fraction,
                       ", ".join(r.upper() for r in fractions.ranges))
    n_partial = sum(s.sun.partial for s in out)
    if n_partial:
        logger.warning("%d of %d spectra fitted have part of the sun out of view "
                       "(sun_partial): their columns and Xgas read low; quote "
                       "absolute values from the others", n_partial, len(out))
    if not out:
        if low_sun.all():
            raise PlumeIRError(
                f"Every spectrum is below GEOMETRY.min_elev ({geometry.min_elev} deg): "
                f"solar elevation {np.nanmin(elev):.2f}-{np.nanmax(elev):.2f} deg")
        raise PlumeIRError(
            f"No spectrum left: {int(low_sun.sum())} below GEOMETRY.min_elev, "
            f"{int(dim.sum())} below PREPROCESS.min_sun_fraction ({fractions.min_fraction:g})")
    e = np.array([s.sun.elevation for s in out])
    sg = np.array([s.sun.sigma_elev for s in out])
    logger.info("Solar elevation %.2f-%.2f deg (airmass %.2f-%.2f); elevation "
                "uncertainty median %.3f deg, max %.3f deg (tracking: %s)",
                e.min(), e.max(), 1 / np.sin(np.radians(e.max())),
                1 / np.sin(np.radians(e.min())), np.median(sg), sg.max(),
                geometry.tracking)
    return out
