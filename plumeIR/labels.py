"""
Display names and units of what plumeIR plots: one table for every figure.

Plain (mathtext) strings, no Matplotlib: ``plumeIR.quantities`` labels its
values with them, and so does every plotting module.
"""

from __future__ import annotations

import re

from plumeIR.constants import PRETTY_NAMES

#: Column units, by whether the quantity is a mass column.
COLUMN_UNITS: dict[bool, str] = {False: r"molec cm$^{-2}$", True: r"g m$^{-2}$"}

#: Units of the parameters that have one (columns: :data:`COLUMN_UNITS`).
PARAMETER_UNITS: dict[str, str] = {
    "plume_temp": "K", "plumeE_temp": "K", "atm_temp": "K", "source_temp": "K",
    "dt_prox": "K", "dt_dist": "K",
    "fov": "rad", "max_opd": "cm", "shift": r"cm$^{-1}$", "broad_width": r"cm$^{-1}$",
}

#: Per-spectrum quantities of the whole series: ``(label, unit)``.
SERIES_LABELS: dict[str, tuple[str, str]] = {
    "sun_fraction":     ("Sun fraction", ""),
    "sun_fraction_mir": ("Sun fraction (MIR)", ""),
    "sun_fraction_nir": ("Sun fraction (NIR)", ""),
    "sun_elev":         ("Sun elevation", "°"),
    "sun_az":           ("Sun azimuth", "°"),
    "sun_sigma_elev":   ("Sun elevation error", "°"),
    "airmass":          ("Airmass (plane-parallel)", ""),
    "tracer_path":      ("Path from the tracer", "km"),
    "bkg_a":            ("Self-emission scale a", ""),
    "bkg_heldout_rms":  ("Background held-out rms", "counts"),
    "reg_eps":          ("Wavenumber scale ε", ""),
    "reg_lag_mid":      ("Lag at mid-range", r"cm$^{-1}$"),
    "reg_s0":           ("Shift s0", r"cm$^{-1}$"),
    "reg_rms":          ("Lag rms", r"cm$^{-1}$"),
    "env_peak":         ("Top-hull peak", ""),
    "env_peak_wn":      ("Peak position", r"cm$^{-1}$"),
    "env_integral":     ("Integrated top hull", ""),
    "env_scale":        ("Relative scale f", ""),
    "dT":               ("Relative temperature ΔT", "K"),
    "env_bt_opaque":    ("Opaque-band air temperature", "K"),
}


def pretty(name: str) -> str:
    """Display name of a species or parameter (mathtext), or the name itself."""
    return PRETTY_NAMES.get(name, name)


def plain(text: str) -> str:
    """A mathtext label for the terminal: ``molec cm$^{-2}$`` as ``molec cm-2``."""
    return re.sub(r"\$|\^|\{|\}|_(?=\d)|\\mathrm", "", text)


def with_unit(label: str, unit: str) -> str:
    """``'label [unit]'``, or the label alone without a unit."""
    return f"{label} [{unit}]" if unit else label


def series_label(name: str) -> str:
    """Axis label of a series-wide quantity, or its name when it has none."""
    return with_unit(*SERIES_LABELS.get(name, (name, "")))


def parameter_unit(name: str) -> str:
    """Unit of a parameter that is not a column (``''`` when it has none)."""
    if name.startswith("r0_"):
        return "µm"
    return PARAMETER_UNITS.get(name, "")
