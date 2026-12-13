"""
``plumeIR sun``: check a solar config against its spectra before fitting.

    plumeIR sun CONFIG [--csv FILE]

A solar retrieval depends on the sun's elevation for each spectrum, so on the
site, the instrument clock and ``utc_offset``, and nothing in a fit says when
one of them is wrong.  This command loads the spectra as a run would
(:func:`plumeIR.series.prepare.prepare_spectra`) and reports the UTC times, where
the sun was, how much of it each spectrum saw and which spectra a run would
skip.  It runs no RFM calculation, fits nothing and creates no results folder.

Exit status: 0 when a run could start, 1 on a configuration or data error,
when no spectrum would be fitted, or when the solar line spectrum is missing.
"""

from __future__ import annotations

import argparse
import logging
from pathlib import Path

from plumeIR.exceptions import PlumeIRError
from plumeIR.series.sun_check import check_solar_config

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
        lines, ok = check_solar_config(config, args.csv)
    except (PlumeIRError, OSError) as exc:
        logger.error("%s", exc)
        return 1
    print("\n".join(lines))
    return 0 if ok else 1


if __name__ == "__main__":
    raise SystemExit(main())
