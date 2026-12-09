"""
``plumeIR sun``: check a solar config against its spectra before fitting.

    plumeIR sun CONFIG [--csv FILE]

A solar retrieval depends on the sun's elevation for each spectrum, so on the
site, the instrument clock and ``utc_offset``, and nothing in a fit says when
one of them is wrong.  This command loads the spectra as a run would
(:func:`plumeIR.pipeline.prepare_spectra`) and reports the UTC times, where
the sun was, how much of it each spectrum saw and which spectra a run would
skip.  It runs no RFM calculation, fits nothing and creates no results folder.

Exit status: 0 when a run could start, 1 on a configuration or data error,
when no spectrum would be fitted, or when the solar line spectrum is missing.
"""

from __future__ import annotations

import argparse
import logging
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pandas as pd

from plumeIR.config.builder import build_from_config
from plumeIR.config.objects import SolarGeometry
from plumeIR.ephemeris import solar_position
from plumeIR.exceptions import PlumeIRError
from plumeIR.pipeline import prepare_spectra
from plumeIR.preprocess.sun import observe_sun
from plumeIR.reference.solar_spectrum import locate_solar_spectrum
from plumeIR.spectra.spectrum import Spectrum

logger = logging.getLogger(__name__)


def build_parser() -> argparse.ArgumentParser:
    """Arguments of ``plumeIR sun``."""
    p = argparse.ArgumentParser(
        prog="plumeIR sun",
        description="Check a solar config before fitting: UTC times, the sun's elevation "
                    "and azimuth, how much of the sun each spectrum saw, and which spectra "
                    "a run would skip. Nothing is fitted.")
    p.add_argument("config", type=Path, metavar="CONFIG",
                   help="a config file with *GEOMETRY type : solar")
    p.add_argument("--csv", type=Path, metavar="FILE",
                   help="also write one row per spectrum: time, elevation, azimuth, "
                        "sun fraction, and whether it would be fitted")
    return p


def _positions(times: list[datetime | None],
               geometry: SolarGeometry) -> tuple[np.ndarray, np.ndarray]:
    """Elevation and azimuth of the sun per spectrum [deg], NaN where unknown."""
    n = len(times)
    if geometry.elev is not None:
        return np.full(n, float(geometry.elev)), np.full(n, np.nan)
    if any(t is None for t in times):
        return np.full(n, np.nan), np.full(n, np.nan)
    pos = solar_position(times, geometry.lat, geometry.lon)
    return np.atleast_1d(pos.elevation), np.atleast_1d(pos.azimuth)


def _time_lines(spectra: list[Spectrum], geometry: SolarGeometry,
                elevation: np.ndarray, azimuth: np.ndarray) -> list[str]:
    """The first and last spectrum: file clock, UTC, and the sun's position."""
    times = [s.time_utc for s in spectra]
    if any(t is None for t in times):
        return ["times           not known in UTC (set *DATA utc_offset)"]
    order = sorted(range(len(times)), key=lambda i: times[i])
    lines = []
    for label, i in (("first spectrum", order[0]), ("last spectrum", order[-1])):
        line = f"{label:15s} {times[i]:%Y-%m-%d %H:%M:%S} UTC"
        if spectra[i].timestamp is not None:
            line += f" (file clock {spectra[i].timestamp:%H:%M:%S})"
        line += f"   elevation {elevation[i]:.2f}"
        if np.isfinite(azimuth[i]):
            line += f", azimuth {azimuth[i]:.1f}"
        lines.append(line + " deg")
    if geometry.elev is None:
        later = [t + timedelta(minutes=1) for t in times]
        rate = np.abs(_positions(later, geometry)[0] - elevation).max()
        lines.append(f"                1 minute of clock error moves the elevation by "
                     f"up to {rate:.3f} deg")
    return lines


def check(config: str | Path, csv: str | Path | None = None) -> tuple[list[str], bool]:
    """
    Check a solar config against its spectra.

    Parameters
    ----------
    config : str or Path
        Config file.
    csv : str, Path or None
        Where to write the per-spectrum table, if wanted.

    Returns
    -------
    lines : list of str
        The report.
    ok : bool
        Whether a run could start: at least one spectrum to fit, and the
        solar line spectrum in place.

    Raises
    ------
    PlumeIRError
        On a config or data error, or a config that is not solar.
    """
    cfg = build_from_config(config)
    geometry = cfg["geometry"]
    if not isinstance(geometry, SolarGeometry):
        raise PlumeIRError(f"{config} is not a solar config (*GEOMETRY type : solar)")
    _, spectra, fractions = prepare_spectra(cfg)
    elevation, azimuth = _positions([s.time_utc for s in spectra], geometry)

    lines = [f"config          {Path(config)}"]
    if geometry.lat is not None and geometry.lon is not None:
        lines.append(f"site            lat {geometry.lat:g}, lon {geometry.lon:g} deg "
                     f"(north and east positive), {geometry.obs_height:g} km")
    lines.append(f"spectra         {len(spectra)} loaded")
    lines += _time_lines(spectra, geometry, elevation, azimuth)

    ok = True
    try:
        kept = observe_sun(spectra, geometry, fractions)
    except PlumeIRError as exc:
        kept, ok = [], False
        problem = str(exc)
    n_low = int(np.sum(elevation < geometry.min_elev))
    lines.append(f"low sun         {n_low} of {len(spectra)} below min_elev "
                 f"{geometry.min_elev:g} deg (skipped)")
    lines += fractions.summary_lines()
    if kept:
        sigma = np.array([s.sun.sigma_elev for s in kept])
        lines.append(f"to fit          {len(kept)} spectra; elevation uncertainty median "
                     f"{np.median(sigma):.3f}, max {sigma.max():.3f} deg "
                     f"(tracking: {geometry.tracking})")
    else:
        lines.append(f"to fit          none: {problem}")

    try:
        lines.append(f"solar lines     {locate_solar_spectrum()}")
    except PlumeIRError as exc:
        ok = False
        lines.append(f"solar lines     MISSING: {exc}")

    if csv is not None:
        files = [s.filename for s in spectra]
        table = fractions.table([f.name if f is not None else "" for f in files])
        table = table.rename(columns={"spectrum_id": "file"})
        table.insert(1, "time_utc", pd.Series([s.time_utc for s in spectra], dtype=object))
        table.insert(2, "elevation", elevation)
        table.insert(3, "azimuth", azimuth)
        kept_files = {s.filename for s in kept}
        table["fitted"] = [f in kept_files for f in files]
        path = Path(csv).expanduser()
        path.parent.mkdir(parents=True, exist_ok=True)
        table.to_csv(path, index=False)
        lines.append(f"table           {path}")
    return lines, ok


def main(argv: list[str] | None = None) -> int:
    """
    Entry point of ``plumeIR sun``.

    Returns
    -------
    int
        Exit status: 0 when a run could start, else 1.
    """
    args = build_parser().parse_args(argv)
    # The report repeats what the library logs, so only errors reach the console.
    logging.basicConfig(level=logging.ERROR, format="%(levelname)-7s %(message)s")
    config = args.config.expanduser()
    if not config.is_file():
        logger.error("Config file not found: %s", config)
        return 1
    try:
        lines, ok = check(config, args.csv)
    except (PlumeIRError, OSError) as exc:
        logger.error("%s", exc)
        return 1
    print("\n".join(lines))
    return 0 if ok else 1


if __name__ == "__main__":
    raise SystemExit(main())
