"""``python -m plumeIR``: the command line (:mod:`plumeIR.cli.main`)."""

import sys

if __name__ == "__main__":
    # Imported under the guard: a parallel run's spawned workers re-import
    # this module and need none of the command line.
    from plumeIR.cli.main import main

    sys.exit(main())
