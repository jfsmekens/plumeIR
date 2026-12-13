"""
plumeIR.layouts — figures assembled from several plots and kept current as
what they show changes: the live canvas and the inspector of a series, and
the analysis overview.

A layout arranges plot functions and artist classes (``plumeIR.plotting``)
and holds what it shows; nothing below it imports it
(``test/test_layering.py``).  A GUI arranges the same plots its own way.
"""
