"""
``plumeIR example-data``: download the example datasets.

    plumeIR example-data [NAME ...] [--to DIR]

Without a name it lists the datasets.  Each is fetched by
:func:`plumeIR.example_data.fetch_example_data` into ``DIR`` (default
``data``): run from the root of a plumeIR clone, the example configs then run
as they are.
"""

from __future__ import annotations

import argparse
import logging
from pathlib import Path

from plumeIR.example_data import DATASETS, DEFAULT_FOLDER, ExampleDataError, fetch_example_data

logger = logging.getLogger(__name__)


def build_parser() -> argparse.ArgumentParser:
    """Arguments of ``plumeIR example-data``."""
    p = argparse.ArgumentParser(
        prog="plumeIR example-data",
        description="Download the example spectra (CC BY 4.0), check them and unpack "
                    "them where the example configs look. Without NAME, list them.")
    p.add_argument("names", nargs="*", metavar="NAME",
                   help=f"datasets to fetch: {', '.join(DATASETS)}, or all")
    p.add_argument("--to", type=Path, default=Path(DEFAULT_FOLDER), metavar="DIR",
                   help="parent folder (default: ./%(default)s, where the example "
                        "configs look when run from the root of a clone)")
    return p


def main(argv: list[str] | None = None) -> int:
    """
    Entry point of ``plumeIR example-data``.

    Returns
    -------
    int
        Exit status: 0, or 1 with the reason logged.
    """
    args = build_parser().parse_args(argv)
    logging.basicConfig(level=logging.INFO, format="%(asctime)s %(levelname)-7s %(message)s",
                        datefmt="%H:%M:%S")
    names = list(DATASETS) if "all" in args.names else args.names
    if not names:
        for ds in DATASETS.values():
            print(f"{ds.name:<9} {ds.size / 1e6:4.0f} MB  {ds.description}\n"
                  f"{'':<9} -> {args.to / ds.folder}, read by {ds.config}")
        return 0
    try:
        for name in names:
            fetch_example_data(name, args.to)
    except (ExampleDataError, OSError) as exc:
        logger.error("%s", exc)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
