"""
Stored fits (``fits.npz``): every fit's spectra and covariance, written by a
run and read to inspect it.
"""

from __future__ import annotations

import os
from collections.abc import Iterable
from dataclasses import dataclass
from pathlib import Path

import numpy as np

from plumeIR.constants import LEGACY_PARAMETER_NAMES
from plumeIR.exceptions import ResultsFolderError
from plumeIR.regression import MAX_CORRELATION
from plumeIR.retrieval.results import r_squared

from plumeIR.series.names import CONFIG_NAME, FITS_NAME


#: Layout version of ``fits.npz``; bumped when its keys change meaning.
#: 2 (2026-11-18): adds each fit's parameter covariance (``W.varied``,
#: ``W.covariance``).  Version 1 files are still read, without it.
FITS_FORMAT = 2

#: Layout versions :func:`read_fits` reads.
FITS_FORMATS_READ = (1, 2)


@dataclass(frozen=True)
class StoredFit:
    """
    One window's fit of one spectrum, as stored in ``fits.npz``.

    Carries what a fit panel draws, nothing a refit would need: the arrays of
    :class:`~plumeIR.retrieval.results.FitResult` on the measurement grid, and
    its status.  The fitted parameters are in ``results_long.csv``.

    Attributes
    ----------
    window_label, spectrum_id : str
    success : bool
    wn, measured, model : np.ndarray
        Shape ``(n_wn,)``, exactly as fitted (float64).
    continuum : np.ndarray or None
        ``FitResult.continuum``: background polynomial (layer, solar) or
        clear-sky model (emission); ``None`` where the forward model gives none.
    """
    window_label: str
    spectrum_id:  str
    success:      bool
    wn:           np.ndarray
    measured:     np.ndarray
    model:        np.ndarray
    continuum:    np.ndarray | None = None

    @property
    def residual(self) -> np.ndarray:
        """Measured − model, shape ``(n_wn,)``."""
        return self.measured - self.model

    @property
    def r2(self) -> float:
        """Coefficient of determination, as ``FitResult.r2``."""
        return r_squared(self.measured, self.model)


def _pad(rows: list[np.ndarray | None], width: int) -> np.ndarray:
    """Stack rows of unequal length into ``(n, width)``, NaN-padded."""
    out = np.full((len(rows), width), np.nan)
    for i, r in enumerate(rows):
        if r is not None:
            out[i, :len(r)] = r
    return out


def _covariances(fits: list) -> tuple[list[str], np.ndarray]:
    """
    The varied parameters of a window's fits and their covariances.

    Parameters
    ----------
    fits : list of FitResult or None
        One window's fit of each spectrum (``None`` where it has none).

    Returns
    -------
    varied : list of str
        Every varied name, in the order of the first fit that has it.
    covariance : np.ndarray
        Shape ``(n, k, k)``; NaN where a fit has no covariance or did not
        vary a parameter.
    """
    varied: list[str] = []
    for fr in fits:
        for name in (() if fr is None else fr.varied_names):
            if name not in varied:
                varied.append(name)
    pos = {name: i for i, name in enumerate(varied)}
    out = np.full((len(fits), len(varied), len(varied)), np.nan)
    for i, fr in enumerate(fits):
        if fr is None or fr.covariance is None:
            continue
        c = np.asarray(fr.covariance, dtype=float)
        if c.shape != (len(fr.varied_names),) * 2:
            continue
        j = np.asarray([pos[name] for name in fr.varied_names], dtype=int)
        out[i][np.ix_(j, j)] = c
    return varied, out


def write_fits(items: Iterable, results_dir: Path) -> Path:
    """
    Store every fit of a run in ``fits.npz``, for inspection after the run.

    Parameters
    ----------
    items : iterable of SpectrumFits
        The run's stream items, in any order (a parallel run's completion
        order); stored in input order.  A stopped run stores what finished.
    results_dir : Path
        The results folder.

    Returns
    -------
    Path
        The written file.

    Notes
    -----
    Keys, for ``n`` spectra and each window label ``W`` (float64, NaN-padded
    where a spectrum's grid is shorter than the longest)::

        format          int, :data:`FITS_FORMAT`
        windows         (n_windows,) str, in config order
        spectrum_index  (n,) int, position in the run's input order
        spectrum_id     (n,) str
        spec_type       (n,) str, ``SpectrumType`` name ('' if unknown)
        W.wn            (n_wn,), or (n, n_wn) when grids differ
        W.n_wn          (n,) int, points of each spectrum's grid
        W.success       (n,) bool
        W.measured, W.model    (n, n_wn)
        W.continuum     (n, n_wn), absent when no fit had one; NaN rows
                        where a fit had none
        W.varied        (k,) str, the varied parameters of the window, in
                        the optimizer order of its first fit (format 2)
        W.covariance    (n, k, k), each fit's parameter covariance
                        (``FitResult.covariance``) in that order; NaN where a
                        fit has none or did not vary that parameter
                        (format 2)

    Written to a temporary name and renamed, so a folder never holds half a
    file.
    """
    items = sorted(items, key=lambda it: it.index)
    windows: list[str] = []
    for it in items:
        for fr in it.fits:
            if fr.window_label not in windows:
                windows.append(fr.window_label)

    arrays: dict[str, np.ndarray] = {
        "format": np.asarray(FITS_FORMAT),
        "windows": np.asarray(windows, dtype=str),
        "spectrum_index": np.asarray([it.index for it in items], dtype=int),
        "spectrum_id": np.asarray(
            [str(it.fits[0].spectrum_id) if it.fits else str(it.index)
             for it in items], dtype=str),
        "spec_type": np.asarray(
            [getattr(getattr(it.spectrum, "spec_type", None), "name", "")
             for it in items], dtype=str),
    }
    for w in windows:
        fits = [next((fr for fr in it.fits if fr.window_label == w), None)
                for it in items]
        n_wn = np.asarray([0 if fr is None else len(fr.wn) for fr in fits], dtype=int)
        width = int(n_wn.max()) if len(n_wn) else 0
        grids = [fr.wn for fr in fits if fr is not None]
        same = all(len(g) == len(grids[0]) and np.array_equal(g, grids[0])
                   for g in grids)
        arrays[f"{w}.wn"] = (np.asarray(grids[0], dtype=float) if grids and same
                             else _pad([None if fr is None else fr.wn
                                        for fr in fits], width))
        arrays[f"{w}.n_wn"] = n_wn
        arrays[f"{w}.success"] = np.asarray(
            [fr is not None and bool(fr.success) for fr in fits], dtype=bool)
        arrays[f"{w}.measured"] = _pad([None if fr is None else fr.measured
                                        for fr in fits], width)
        arrays[f"{w}.model"] = _pad([None if fr is None else fr.model
                                     for fr in fits], width)
        conts = [None if fr is None else fr.continuum for fr in fits]
        if any(c is not None for c in conts):
            arrays[f"{w}.continuum"] = _pad(conts, width)
        varied, cov = _covariances(fits)
        arrays[f"{w}.varied"] = np.asarray(varied, dtype=str)
        arrays[f"{w}.covariance"] = cov

    path = results_dir / FITS_NAME
    tmp = results_dir / (FITS_NAME + ".part")
    with open(tmp, "wb") as fh:
        np.savez_compressed(fh, **arrays)
    os.replace(tmp, path)
    return path


class FitArchive:
    """
    The fits of a finished run, read from ``fits.npz``.

    Spectra are indexed ``0 … n-1`` in input order, the order of
    ``results_long.csv``.  Arrays are loaded once; :meth:`fits` slices them.

    Parameters
    ----------
    arrays : dict[str, np.ndarray]
        The file's contents (:func:`read_fits`).
    """

    def __init__(self, arrays: dict[str, np.ndarray]) -> None:
        self._a = arrays
        self.windows: list[str] = [str(w) for w in arrays["windows"]]
        self.spectrum_index: np.ndarray = arrays["spectrum_index"]
        self.spectrum_ids: list[str] = [str(s) for s in arrays["spectrum_id"]]
        self.spec_types: list[str] = [str(s) for s in arrays["spec_type"]]

    def __len__(self) -> int:
        return len(self.spectrum_ids)

    def fit(self, k: int, window: str) -> StoredFit:
        """Window ``window``'s fit of the ``k``-th spectrum (input order)."""
        a = self._a
        n = int(a[f"{window}.n_wn"][k])
        wn = a[f"{window}.wn"]
        wn = wn[:n] if wn.ndim == 1 else wn[k, :n]
        cont = a.get(f"{window}.continuum")
        cont = None if cont is None else cont[k, :n]
        if cont is not None and not np.any(np.isfinite(cont)):
            cont = None
        return StoredFit(window_label=window, spectrum_id=self.spectrum_ids[k],
                         success=bool(a[f"{window}.success"][k]), wn=wn,
                         measured=a[f"{window}.measured"][k, :n],
                         model=a[f"{window}.model"][k, :n], continuum=cont)

    def fits(self, k: int) -> dict[str, StoredFit]:
        """Every window's fit of the ``k``-th spectrum, by label, in window order."""
        return {w: self.fit(k, w) for w in self.windows}

    @property
    def has_covariance(self) -> bool:
        """Whether the file holds the fits' covariances (format 2 onwards)."""
        return all(f"{w}.covariance" in self._a for w in self.windows)

    def correlation(self, window: str, a: str, b: str) -> np.ndarray:
        """
        Correlation of the fit errors of parameters ``a`` and ``b`` in
        ``window``, per spectrum (input order).

        Parameters
        ----------
        window : str
        a, b : str
            Varied parameter names.

        Returns
        -------
        np.ndarray
            Shape ``(n,)``; NaN where a fit has no covariance, did not vary
            either parameter, or a variance is not positive.

        Raises
        ------
        KeyError
            For a window without stored covariances (a format 1 file), or a
            parameter the window never varied.
        """
        key = f"{window}.covariance"
        if key not in self._a:
            raise KeyError(f"{window}: no covariances stored (fits.npz format 1)")
        # A results folder written before 2026-11-19 stores former parameter names.
        names = [LEGACY_PARAMETER_NAMES.get(str(v), str(v))
                 for v in self._a[f"{window}.varied"]]
        for name in (a, b):
            if name not in names:
                raise KeyError(f"{window}: {name!r} is not a varied parameter "
                               f"(varied: {names})")
        c = self._a[key]
        i, j = names.index(a), names.index(b)
        with np.errstate(invalid="ignore", divide="ignore"):
            var_a, var_b = c[:, i, i], c[:, j, j]
            ok = (var_a > 0) & (var_b > 0)
            return np.where(ok, c[:, i, j] / np.sqrt(np.where(ok, var_a * var_b, 1.0)), np.nan)


def error_correlation(fits: FitArchive | None, x, y, ids: Iterable[str]) -> np.ndarray | float:
    """
    Correlation of two per-spectrum quantities' errors, where one window
    fitted both, for the ODR weights; 0 otherwise.

    Parameters
    ----------
    fits : FitArchive or None
        A results folder's stored fits; 0 without them.
    x, y : Quantity
        From :class:`plumeIR.quantities.QuantityTable`.
    ids : iterable of str
        The spectra, in the order wanted.

    Returns
    -------
    np.ndarray or float
        One value per spectrum, clipped to ±``MAX_CORRELATION``; a spectrum
        without a stored fit gives 0.  The scalar 0.0 when no window fitted
        both quantities.
    """
    if fits is None or x.window is None or x.window != y.window:
        return 0.0
    try:
        r = fits.correlation(x.window, x.name.removeprefix(f"{x.window}_"),
                             y.name.removeprefix(f"{y.window}_"))
    except KeyError:
        return 0.0
    by_id = dict(zip(fits.spectrum_ids, r))
    r = np.array([by_id.get(i, np.nan) for i in ids], dtype=float)
    return np.clip(np.nan_to_num(r, nan=0.0), -MAX_CORRELATION, MAX_CORRELATION)


def read_fits(results_dir: str | Path) -> FitArchive:
    """
    Read a results folder's ``fits.npz``.

    Parameters
    ----------
    results_dir : str or Path

    Returns
    -------
    FitArchive

    Raises
    ------
    ResultsFolderError
        If the file is missing (a run written before fits were stored) or of
        an unknown layout.
    """
    path = Path(results_dir).expanduser() / FITS_NAME
    if not path.is_file():
        raise ResultsFolderError(
            f"{path.parent} has no {FITS_NAME}: it was written before runs "
            f"stored their fits (plumeIR M3c, 2026-11-12), so its fits cannot "
            f"be shown. Its tables are complete; rerun its {CONFIG_NAME} to "
            f"inspect the fits")
    with np.load(path, allow_pickle=False) as npz:
        arrays = {k: npz[k] for k in npz.files}
    version = int(arrays.get("format", -1))
    if version not in FITS_FORMATS_READ:
        raise ResultsFolderError(f"{path}: layout version {version}, this plumeIR "
                             f"reads versions {FITS_FORMATS_READ}")
    return FitArchive(arrays)
