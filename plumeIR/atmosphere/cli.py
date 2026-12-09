"""
``plumeIR sounding``: fetch the sounding a run would use, to inspect it first.

    plumeIR sounding --lat LAT --lon LON --time TIME [--max-km KM]
                     [--max-hours H] [--climatology ATM --obs-height KM]
                     [--output-dir DIR] [--cache-dir DIR]

Finds the sounding exactly as ``*GEOMETRY sounding : auto`` does
(:func:`plumeIR.atmosphere.fetch.find_sounding`, same cache), copies it to
``--output-dir`` and, with ``--climatology``, writes the profile merged from
it there too, so it can be read, plotted or edited and then given to a run
as ``sounding : <file>``.
"""

from __future__ import annotations

import argparse
import logging
import shutil
from datetime import datetime, timezone
from pathlib import Path

from plumeIR.exceptions import PlumeIRError

logger = logging.getLogger(__name__)


def _utc(text: str) -> datetime:
    t = datetime.fromisoformat(text)
    return t.replace(tzinfo=timezone.utc) if t.tzinfo is None else t.astimezone(timezone.utc)


def build_parser() -> argparse.ArgumentParser:
    """Arguments of ``plumeIR sounding``."""
    from plumeIR.config.keys import KEYS
    p = argparse.ArgumentParser(
        prog="plumeIR sounding",
        description="Download the radiosonde sounding nearest a site and time "
                    "(University of Wyoming archive), as *GEOMETRY sounding : auto does.")
    p.add_argument("--lat", type=float, required=True, help="site latitude [deg N]")
    p.add_argument("--lon", type=float, required=True, help="site longitude [deg E]")
    p.add_argument("--time", type=_utc, required=True,
                   help="time, ISO 8601 (UTC unless an offset is given), e.g. 2021-08-12T14:30")
    p.add_argument("--max-km", type=float,
                   default=KEYS[("GEOMETRY", "sounding_max_km")].default,
                   help="farthest station [km] (default %(default)s)")
    p.add_argument("--max-hours", type=float,
                   default=KEYS[("GEOMETRY", "sounding_max_hours")].default,
                   help="farthest launch from --time [h] (default %(default)s)")
    p.add_argument("--climatology", type=Path,
                   help="also write the profile merged into this RFM .atm "
                        "(a bare name is looked for in RFM's atm directory)")
    p.add_argument("--obs-height", type=float, default=0.0,
                   help="observer height [km], to extend the profile down to (default 0)")
    p.add_argument("--output-dir", type=Path, default=Path("."),
                   help="where the files go (default: the working directory)")
    p.add_argument("--cache-dir", type=Path,
                   help="download cache (default: the reference cache, ~/.plumeIR/cache)")
    return p


def main(argv: list[str] | None = None) -> int:
    """
    Entry point of ``plumeIR sounding``.

    Returns
    -------
    int
        Exit status: 0, or 1 with the reason logged.
    """
    args = build_parser().parse_args(argv)
    logging.basicConfig(level=logging.INFO, format="%(asctime)s %(levelname)-7s %(message)s",
                        datefmt="%H:%M:%S")
    from plumeIR.atmosphere import find_sounding, read_sounding
    from plumeIR.atmosphere.profile import check_profile, extend_to, merge_sounding, write_profile
    cache = (args.cache_dir or Path.home() / ".plumeIR" / "cache").expanduser()
    out = args.output_dir.expanduser()
    out.mkdir(parents=True, exist_ok=True)
    try:
        choice = find_sounding(args.lat, args.lon, args.time, cache,
                               max_km=args.max_km, max_hours=args.max_hours)
        dest = out / choice.path.name
        if dest.resolve() != choice.path.resolve():
            shutil.copyfile(choice.path, dest)
        logger.info("Sounding written: %s", dest)
        if args.climatology is not None:
            from rfmwrapper import readAtm

            from plumeIR.config.paths import resolve_path, rfm_atm_dir
            atm_dir = rfm_atm_dir()
            clim_path = resolve_path(str(args.climatology), Path.cwd(),
                                     [atm_dir] if atm_dir else [])
            clim = readAtm(str(clim_path))
            atm, info = merge_sounding(clim, read_sounding(dest), args.lat)
            atm = extend_to(atm, args.obs_height, args.lat)
            check_profile(atm)
            path = write_profile(atm, out, [
                f"merged from {clim_path.name} and {dest.name} "
                f"({choice.station} {choice.name}, {choice.launch:%Y-%m-%d %H} UTC)"])
            logger.info("Profile written: %s", path)
    except (PlumeIRError, OSError) as exc:
        logger.error("%s", exc)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
