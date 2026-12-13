"""
plumeIR.cli — the command line: arguments in, library calls out.

``plumeIR CONFIG`` (:mod:`.main`), ``plumeIR analyse`` (:mod:`.analyse`),
``plumeIR plot`` (:mod:`.plot`), ``plumeIR sun`` (:mod:`.sun`) and
``plumeIR sounding`` (:mod:`.sounding`).  Nothing here computes a number the
library does not; the layering test (``test/test_layering.py``) keeps every
other layer from importing it.
"""
