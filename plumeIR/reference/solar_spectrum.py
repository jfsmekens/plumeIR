"""
Solar line spectrum for the solar geometry.

The sun's own absorption lines sit in every solar-occultation spectrum and
pass through the atmosphere and the instrument with the telluric lines.
Without them the fits leave a fixed residual in every spectrum: on the
2021-08-12 data, the ACE-FTS solar atlas explains 57-74% of the common
residual in the SO2 and N2O windows (measured 2026-12-02).

The spectrum is always on in solar fits and has no config key (developer,
2026-12-02).  It is the ACE-FTS solar atlas (Hase et al. 2010, JQSRT 111,
521-528): an exo-atmospheric, continuum-normalised transmittance (solar
lines only), a two-column text file (wavenumber [cm⁻¹], transmittance).
:func:`locate_solar_spectrum` finds it: bundled with the package once its
licence is cleared, until then at :data:`USER_ATLAS`.  A missing atlas is an
error, never a fit without solar lines.  It is averaged onto the model grid
and multiplied into the transmittance before the instrument line shape.

The Doppler shift between solar and telluric lines (Earth's orbital and
rotational motion, solar rotation: up to ~0.02 cm⁻¹ at 2500 cm⁻¹) is not
applied: it is a twenty-fifth of the line width at these resolutions, and
the fitted ``shift`` moves solar and telluric lines together.
"""

from __future__ import annotations

import hashlib
import logging
from pathlib import Path

import numpy as np

from plumeIR.exceptions import ReferenceComputationError

logger = logging.getLogger(__name__)

#: File name of the ACE-FTS solar atlas.
ATLAS_NAME = "ace-solar-spectrum.txt"

#: Where the atlas will be bundled with the package (pending its licence).
BUNDLED_ATLAS = Path(__file__).resolve().parent.parent / "data" / "solar" / ATLAS_NAME

#: Where the atlas is looked for until it is bundled.
USER_ATLAS = Path.home() / ".plumeIR" / "data" / "solar" / ATLAS_NAME

#: Searched in this order.
ATLAS_LOCATIONS: tuple[Path, ...] = (BUNDLED_ATLAS, USER_ATLAS)

#: Citation recorded in summary.txt.
ATLAS_CITATION = ("Hase, F., Wallace, L., McLeod, S. D., Harrison, J. J. and "
                  "Bernath, P. F. (2010), The ACE-FTS atlas of the infrared "
                  "solar spectrum, JQSRT 111, 521-528")

#: Where to obtain it.
ATLAS_SOURCE = "https://databace.scisat.ca/solarspectrum/ (file ace-solar-spectrum.txt)"

#: Transmittances outside this range mean the file is not a normalised
#: solar transmittance (a radiance, a percentage, a wrong column).
_T_RANGE = (0.0, 1.5)


def locate_solar_spectrum() -> Path:
    """
    The solar atlas file, from :data:`ATLAS_LOCATIONS` in order.

    Returns
    -------
    Path

    Raises
    ------
    ReferenceComputationError
        When no location holds it; the message names where to put it and
        where to obtain it.
    """
    for path in ATLAS_LOCATIONS:
        if path.is_file():
            return path
    raise ReferenceComputationError(
        f"The solar line spectrum, required for every solar fit, was not found "
        f"(looked in: {', '.join(str(p) for p in ATLAS_LOCATIONS)}). Download "
        f"the ACE-FTS solar atlas ({ATLAS_SOURCE}) and save it as "
        f"{USER_ATLAS}.")


def atlas_digest(path: str | Path) -> str:
    """
    SHA-256 of the atlas file, hex.

    Parameters
    ----------
    path : str or Path

    Returns
    -------
    str
    """
    h = hashlib.sha256()
    with Path(path).open("rb") as fh:
        for block in iter(lambda: fh.read(1 << 20), b""):
            h.update(block)
    return h.hexdigest()


def summary_lines() -> list[str]:
    """
    The atlas used, for ``summary.txt``: file, SHA-256 and citation.

    Returns
    -------
    list of str
        A "not found" line when the atlas is missing (the run would have
        failed before fitting).
    """
    try:
        path = locate_solar_spectrum()
    except ReferenceComputationError:
        return ["solar lines     not found"]
    return [f"solar lines     {path}",
            f"                sha256 {atlas_digest(path)}",
            f"                {ATLAS_CITATION}"]


def read_solar_spectrum(path: str | Path) -> tuple[np.ndarray, np.ndarray]:
    """
    Read a solar line spectrum: two numeric columns, wavenumber and
    normalised transmittance.

    Columns may be separated by commas or whitespace; lines that do not
    start with two numbers (headers, comments) are skipped.

    Parameters
    ----------
    path : str or Path
        Text file.

    Returns
    -------
    wn : np.ndarray
        Wavenumber [cm⁻¹], strictly increasing, shape (n,).
    transmittance : np.ndarray
        Normalised solar transmittance, shape (n,).

    Raises
    ------
    ReferenceComputationError
        Unreadable file, fewer than two points, wavenumbers not increasing,
        or values that are not a normalised transmittance.
    """
    path = Path(path)
    rows = []
    try:
        with path.open() as fh:
            for line in fh:
                parts = line.replace(",", " ").split()
                if len(parts) < 2:
                    continue
                try:
                    rows.append((float(parts[0]), float(parts[1])))
                except ValueError:
                    continue
    except OSError as exc:
        raise ReferenceComputationError(f"Solar spectrum {path}: {exc}") from exc
    if len(rows) < 2:
        raise ReferenceComputationError(
            f"Solar spectrum {path}: fewer than two numeric rows (expected "
            f"two columns, wavenumber [cm-1] and normalised transmittance)")
    data = np.asarray(rows, dtype=float)
    wn, t = data[:, 0], data[:, 1]
    if np.any(np.diff(wn) <= 0):
        raise ReferenceComputationError(
            f"Solar spectrum {path}: wavenumbers must increase strictly")
    lo, hi = float(np.nanmin(t)), float(np.nanmax(t))
    if not np.all(np.isfinite(t)) or lo < _T_RANGE[0] or hi > _T_RANGE[1]:
        raise ReferenceComputationError(
            f"Solar spectrum {path}: values {lo:.3g}-{hi:.3g} are not a "
            f"normalised transmittance (expected within {_T_RANGE})")
    return wn, t


def solar_transmittance_on_grid(wn_atlas: np.ndarray, t_atlas: np.ndarray,
                                wn_model: np.ndarray) -> np.ndarray:
    """
    The solar transmittance averaged over each model-grid cell.

    A cell average (from the running integral of the atlas, linear between
    its samples) rather than point sampling: solar lines can be narrower
    than the model spacing, and a cell average keeps their equivalent width.

    Parameters
    ----------
    wn_atlas, t_atlas : np.ndarray
        The atlas (:func:`read_solar_spectrum`).
    wn_model : np.ndarray
        Model grid [cm⁻¹], increasing and evenly spaced, shape (m,).

    Returns
    -------
    np.ndarray
        Shape (m,).

    Raises
    ------
    ReferenceComputationError
        When the atlas does not cover the model grid.
    """
    wn_model = np.asarray(wn_model, dtype=float)
    step = float(np.mean(np.diff(wn_model)))
    edges = np.concatenate([wn_model - 0.5 * step, [wn_model[-1] + 0.5 * step]])
    if edges[0] < wn_atlas[0] or edges[-1] > wn_atlas[-1]:
        raise ReferenceComputationError(
            f"The solar spectrum covers {wn_atlas[0]:.1f}-{wn_atlas[-1]:.1f} cm-1; "
            f"the model grid needs {edges[0]:.1f}-{edges[-1]:.1f} cm-1 (window "
            f"plus model_padding)")
    cum = np.concatenate([[0.0], np.cumsum(0.5 * (t_atlas[1:] + t_atlas[:-1])
                                           * np.diff(wn_atlas))])
    # Running integral at the edges, linear in t between atlas samples.
    j = np.clip(np.searchsorted(wn_atlas, edges) - 1, 0, wn_atlas.size - 2)
    x0, t0 = wn_atlas[j], t_atlas[j]
    slope = (t_atlas[j + 1] - t0) / (wn_atlas[j + 1] - x0)
    dx = edges - x0
    integral = cum[j] + t0 * dx + 0.5 * slope * dx ** 2
    return np.diff(integral) / np.diff(edges)
