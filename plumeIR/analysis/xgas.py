"""
Xgas and its plume excess ΔX for a solar series.

A solar run reports, for every ambient gas, the column-averaged dry-air mole
fraction ``Xgas = VCD / C_dry`` (``xgas_ppm`` in ``results_long.csv``, X1).
For gases with a large ambient column (CO2, CO, CH4, H2O) the plume is not
separable from the atmosphere in the spectrum; it is separated in time:

    out of plume   spectra whose reference plume gas (SO2) is below
                   ``plume_sigma`` × its own fit error (its per-spectrum
                   detection limit)
    background     ``X_bg(t)``, a polynomial of degree ``degree`` in time,
                   fitted (weighted by the Xgas errors) to the out-of-plume
                   spectra of each acquisition segment
    excess         ``ΔX = Xgas − X_bg``, and as a slant column
                   ``ΔSCD = ΔX · C_dry · m`` (``m`` the gas's airmass), which
                   is the fitted slant column minus the background's

Choices (2026-12-02): the threshold is the reference
gas's own detection limit, not a fraction of the series' range, which would
call the least-plume spectra of a series filled with plume "out of plume"; a
segment needs :data:`MIN_BACKGROUND_POINTS` out-of-plume spectra; where none
has enough (a plume over the whole series, as on both solar sets of
2021-08-12) no background and no ΔX are given; the ratio of a total-column
gas to the plume gas then follows the ambient column's drift on the series
line, and only the pooled ratio (one slope, an intercept per window; the
analysis's ``pooled`` option since 2026-12-12) is free of it.  Every Xgas needs the sun at least
``min_visible`` visible, in the visible-fraction range of its own window
(MIR or NIR, :func:`plumeIR.ephemeris.visible_range`), because every column
falls when the sun is partly covered (a common-mode scale error),
1-4% at visible fraction 0.5-0.7: more than any
plume excess of CO2 or CH4.

Nothing here refits; it reads the tables of a results folder.  ΔX of H2O is
computed like any other but its ambient column varies by itself on the time
scales of the plume, so it is rarely a plume quantity.
"""

from __future__ import annotations

import logging
from dataclasses import dataclass, field, replace
from pathlib import Path

import numpy as np
import pandas as pd

from plumeIR.analysis.data import CompositionTable
from plumeIR.config.objects import DUAL_ATM_SUFFIX
from plumeIR.ephemeris import VISIBLE_RANGES, visible_range
from plumeIR.exceptions import PlumeIRError
from plumeIR.retrieval.results import (
    COL_AIRMASS, COL_DRY_AIR, COL_KIND, COL_PARAM, COL_SCD, COL_SPECIES, COL_SPECTRUM,
    COL_SUCCESS, COL_TARGET, COL_WINDOW, COL_XGAS, COL_XGAS_ERR,
)

logger = logging.getLogger(__name__)

#: Out of plume: reference column below this many times its fit error.
DEFAULT_PLUME_SIGMA = 3.0
#: Spectra with less of the sun visible are left out of Xgas and ΔX.
DEFAULT_MIN_VISIBLE = 0.9
#: Degree of the background polynomial in time.
DEFAULT_DEGREE = 1
#: Fewest out-of-plume spectra a segment needs for a background.
MIN_BACKGROUND_POINTS = 10

#: Columns of ``results_wide.csv`` read here.
COL_TIME_UTC = "time_utc"
#: Visible fraction of the sun per range.
COL_VISIBLE = {r: f"sun_fraction_{r}" for r in VISIBLE_RANGES}
#: Names in older results folders: 2026-12-03 to 07 per range, before that one
#: fraction, the median over the fit windows, read as the MIR fraction.
COL_VISIBLE_LEGACY = {**{f"sun_visible_fraction_{r}": c for r, c in COL_VISIBLE.items()},
                      "sun_visible_fraction": COL_VISIBLE["mir"]}
#: Name of the per-spectrum table :func:`write_xgas` writes.
XGAS_NAME = "xgas.csv"


@dataclass(frozen=True)
class XgasSettings:
    """
    Settings of the Xgas / ΔX analysis.

    Attributes
    ----------
    reference : str or None
        Plume gas that decides out of plume; SO2 when it is a target.
    plume_sigma : float
        Out of plume: reference column < ``plume_sigma`` × its error.
    plume_max : float or None
        Also require the reference column below this [molec cm⁻²].
    min_visible : float
        Least visible fraction of the sun for a spectrum to count.
    degree : int
        Degree of the background polynomial in time.
    """
    reference:   str | None = None
    plume_sigma: float = DEFAULT_PLUME_SIGMA
    plume_max:   float | None = None
    min_visible: float = DEFAULT_MIN_VISIBLE
    degree:      int = DEFAULT_DEGREE


@dataclass(frozen=True)
class XgasTrace:
    """
    Xgas of one ambient gas in one window, per spectrum, with its background.

    Arrays have the shape ``(n,)`` of the table's spectra.  Invalid points
    (failed fit, non-finite value, too little sun) are flagged in ``valid``,
    not removed.

    Attributes
    ----------
    gas : str
        The molecule (``CO2`` for the ambient part ``CO2_atm`` of a dual gas).
    parameter, window : str
    target : bool
        A declared target of its window.
    xgas, xgas_err : np.ndarray
        [ppm].
    dry_air, airmass, scd : np.ndarray
        Dry-air column [molec cm⁻²], the gas's airmass, its slant column.
    visible : np.ndarray
        Visible fraction of the sun in the window's range (NaN where
        unknown, which passes).
    visible_range : str
        ``'mir'`` or ``'nir'`` (:func:`plumeIR.ephemeris.visible_range`).
    valid : np.ndarray of bool
    background, background_err : np.ndarray
        ``X_bg`` and its 1σ [ppm]; NaN where no background was fitted.
    """
    gas:            str
    parameter:      str
    window:         str
    target:         bool
    xgas:           np.ndarray = field(repr=False)
    xgas_err:       np.ndarray = field(repr=False)
    dry_air:        np.ndarray = field(repr=False)
    airmass:        np.ndarray = field(repr=False)
    scd:            np.ndarray = field(repr=False)
    visible:        np.ndarray = field(repr=False)
    visible_range:  str
    valid:          np.ndarray = field(repr=False)
    background:     np.ndarray = field(repr=False)
    background_err: np.ndarray = field(repr=False)

    @property
    def label(self) -> str:
        """``XCO2 (FIT1)``."""
        return f"X{self.gas} ({self.window})"

    @property
    def has_background(self) -> bool:
        return bool(np.isfinite(self.background).any())

    def values(self) -> tuple[np.ndarray, np.ndarray]:
        """``(Xgas, error)`` [ppm], NaN where invalid."""
        bad = ~self.valid
        return np.where(bad, np.nan, self.xgas), np.where(bad, np.nan, self.xgas_err)

    def delta(self) -> tuple[np.ndarray, np.ndarray]:
        """``(ΔX, error)`` [ppm]: Xgas less the background, errors in quadrature."""
        x, e = self.values()
        return x - self.background, np.sqrt(e ** 2 + self.background_err ** 2)

    def background_scd(self) -> tuple[np.ndarray, np.ndarray]:
        """The background as a slant column ``X_bg·C_dry·m`` [molec cm⁻²], with its error."""
        k = 1e-6 * self.dry_air * self.airmass
        return self.background * k, self.background_err * k

    def delta_scd(self) -> tuple[np.ndarray, np.ndarray]:
        """``(ΔSCD, error)`` [molec cm⁻²]: ``ΔX·C_dry·m``."""
        d, e = self.delta()
        k = 1e-6 * self.dry_air * self.airmass
        return d * k, e * k


@dataclass(frozen=True)
class XgasTable:
    """
    Xgas of every ambient gas of a series, out-of-plume selection and backgrounds.

    Attributes
    ----------
    spectrum_id : np.ndarray of str
        In the order of the composition table it was built against.
    time : pandas.DatetimeIndex
        Acquisition time as in the composition table (instrument clock).
    time_utc : pandas.DatetimeIndex
        UTC time from ``results_wide.csv`` (NaT where unknown).
    segment : np.ndarray of int
    visible : dict
        ``{range: fractions}``, the visible fraction of the sun per range of
        :data:`plumeIR.ephemeris.VISIBLE_RANGES` (NaN where unknown).
    reference : str or None
    plume, plume_err : np.ndarray
        Reference slant column and error [molec cm⁻²] (NaN without one).
    out_of_plume : np.ndarray of bool
        By the reference gas alone; a trace's background also needs the
        spectrum valid there (enough of the sun in its range).
    traces : tuple of XgasTrace
    settings : XgasSettings
    notes : tuple of str
        Why a background is missing, per segment or for the series.
    """
    spectrum_id:  np.ndarray
    time:         pd.DatetimeIndex
    time_utc:     pd.DatetimeIndex
    segment:      np.ndarray
    visible:      dict = field(repr=False)
    reference:    str | None
    plume:        np.ndarray = field(repr=False)
    plume_err:    np.ndarray = field(repr=False)
    out_of_plume: np.ndarray = field(repr=False)
    traces:       tuple = ()
    settings:     XgasSettings = XgasSettings()
    notes:        tuple = ()

    def __len__(self) -> int:
        return len(self.spectrum_id)

    @property
    def has_background(self) -> bool:
        return any(s.has_background for s in self.traces)

    @property
    def gases(self) -> list[str]:
        return list(dict.fromkeys(s.gas for s in self.traces))

    def get(self, gas: str, window: str | None = None) -> XgasTrace:
        """
        The trace of ``gas``: in ``window``, else its target window, else the first.

        Raises
        ------
        KeyError
            For a gas (or gas and window) without Xgas.
        """
        cands = [s for s in self.traces if s.gas == gas
                 and (window is None or s.window == window)]
        if not cands:
            raise KeyError(f"no Xgas for {gas}" + (f" in {window}" if window else "")
                           + f" (have: {[s.label for s in self.traces]})")
        return next((s for s in cands if s.target), cands[0])

    def to_frame(self) -> pd.DataFrame:
        """
        One row per spectrum and trace: ``spectrum_id``, ``time_utc``,
        ``window``, ``gas``, ``valid``, ``visible``, ``visible_range``,
        ``out_of_plume``,
        ``xgas_ppm``, ``xgas_ppm_error``, ``background_ppm``,
        ``background_ppm_error``, ``delta_ppm``, ``delta_ppm_error``,
        ``delta_scd``, ``delta_scd_error``.
        """
        frames = []
        utc = [t.isoformat() if pd.notna(t) else "" for t in self.time_utc]
        for s in self.traces:
            d, de = s.delta()
            ds, dse = s.delta_scd()
            frames.append(pd.DataFrame({
                COL_SPECTRUM: self.spectrum_id, COL_TIME_UTC: utc, "window": s.window,
                "gas": s.gas, "valid": s.valid, "visible": s.visible,
                "visible_range": s.visible_range,
                "out_of_plume": self.out_of_plume, "xgas_ppm": s.xgas,
                "xgas_ppm_error": s.xgas_err, "background_ppm": s.background,
                "background_ppm_error": s.background_err, "delta_ppm": d,
                "delta_ppm_error": de, "delta_scd": ds, "delta_scd_error": dse}))
        if not frames:
            return pd.DataFrame()
        return pd.concat(frames, ignore_index=True)


def read_observations(results_dir: str | Path) -> pd.DataFrame:
    """
    The per-spectrum observation columns of a series (``results_wide.csv``):
    ``time_utc`` and the visible fractions where present, indexed by
    ``spectrum_id`` (as text).  The names of older results folders are read
    (:data:`COL_VISIBLE_LEGACY`).  Empty for a series without them.
    """
    from plumeIR.series.names import WIDE_NAME

    path = Path(results_dir) / WIDE_NAME
    if not path.is_file():
        return pd.DataFrame()
    wide = pd.read_csv(path, dtype={COL_SPECTRUM: str})
    for old, new in COL_VISIBLE_LEGACY.items():
        if old in wide and new not in wide:
            wide = wide.rename(columns={old: new})
    keep = [c for c in (COL_TIME_UTC, *COL_VISIBLE.values()) if c in wide]
    return wide.set_index(COL_SPECTRUM)[keep]


def full_sun_mask(observations: pd.DataFrame, ids, min_visible: float) -> np.ndarray | None:
    """
    Spectra with enough of the sun in view, in every range measured.

    Parameters
    ----------
    observations : pandas.DataFrame
        :func:`read_observations`.
    ids : sequence of str
        ``spectrum_id`` of the spectra wanted, in order.
    min_visible : float
        Least sun fraction; an unknown fraction passes.

    Returns
    -------
    np.ndarray of bool or None
        ``None`` for a series without sun fractions.
    """
    cols = [c for c in COL_VISIBLE.values() if c in observations]
    if not cols:
        return None
    f = observations.reindex([str(s) for s in ids])[cols].to_numpy(float)
    return ~np.any(f < min_visible, axis=1)


def _per_spectrum(rows: pd.DataFrame, col: str, ids: list[str]) -> np.ndarray:
    rows = rows.drop_duplicates(COL_SPECTRUM)
    return rows.set_index(rows[COL_SPECTRUM].astype(str))[col].reindex(ids).to_numpy()


def _fit_background(t: np.ndarray, x: np.ndarray, e: np.ndarray, sel: np.ndarray,
                    seg: np.ndarray, degree: int, label: str
                    ) -> tuple[np.ndarray, np.ndarray, list[str]]:
    """
    Weighted polynomial in time through the selected points, per segment.

    Time is in hours from each segment's out-of-plume mean (conditioning).
    The covariance is scaled by the reduced χ² where it exceeds 1, so a
    background that scatters more than its errors say is not overstated.

    Returns
    -------
    background, error : np.ndarray
        NaN in segments without enough points.
    notes : list of str
    """
    bg, be = np.full(len(x), np.nan), np.full(len(x), np.nan)
    notes = []
    for k in np.unique(seg):
        here = seg == k
        use = here & sel & np.isfinite(x) & np.isfinite(e) & (e > 0) & np.isfinite(t)
        n = int(use.sum())
        if n < MIN_BACKGROUND_POINTS:
            notes.append(f"{label}: segment {k}: {n} out-of-plume spectra, fewer than "
                         f"{MIN_BACKGROUND_POINTS}: no background")
            continue
        deg = min(degree, n - 2)
        t0 = float(np.mean(t[use]))
        th = (t - t0) / 3600.0
        a = np.vander(th[use], deg + 1)
        w = 1.0 / e[use]
        coef, *_ = np.linalg.lstsq(a * w[:, None], x[use] * w, rcond=None)
        resid = (x[use] - a @ coef) * w
        dof = n - (deg + 1)
        chi2 = float(resid @ resid) / dof if dof > 0 else 1.0
        cov = np.linalg.inv((a * w[:, None]).T @ (a * w[:, None])) * max(chi2, 1.0)
        v = np.vander(th[here], deg + 1)
        bg[here] = v @ coef
        be[here] = np.sqrt(np.einsum("ij,jk,ik->i", v, cov, v))
        span = t[use].min(), t[use].max()
        outside = here & np.isfinite(t) & ((t < span[0]) | (t > span[1]))
        if outside.any():
            notes.append(f"{label}: segment {k}: background extrapolated to "
                         f"{int(outside.sum())} spectra outside its out-of-plume span")
    return bg, be, notes


def xgas_table(results, comp: CompositionTable, observations: pd.DataFrame | None = None,
               settings: XgasSettings | None = None,
               windows=None) -> XgasTable | None:
    """
    Xgas, out-of-plume selection, backgrounds and ΔX of a series.

    Parameters
    ----------
    results : ResultsTable
        The results table (``results_long.csv``).
    comp : CompositionTable
        The series' composition table (its spectrum order, times, segments
        and the reference gas's column).
    observations : pandas.DataFrame or None
        :func:`read_observations`; without it every spectrum counts as fully
        visible and no UTC time is known.
    settings : XgasSettings or None
    windows : sequence of FitWindowConfig or None
        The fit windows, for the visible-fraction range of each (by its
        centre); a window not given takes the MIR range.

    Returns
    -------
    XgasTable or None
        ``None`` for a series without Xgas (not solar, or no latitude).

    Raises
    ------
    PlumeIRError
        For a reference that is not a target gas of the series, or invalid
        settings.
    """
    settings = settings or XgasSettings()
    if settings.degree < 0 or not settings.plume_sigma > 0:
        raise PlumeIRError(f"Xgas settings: degree must be >= 0 and plume_sigma > 0, "
                           f"got {settings.degree}, {settings.plume_sigma}")
    df = results.df
    if COL_XGAS not in df or not df[COL_XGAS].notna().any():
        return None
    ids = [str(s) for s in comp.spectrum_id]
    n = len(ids)
    obs = observations if observations is not None else pd.DataFrame()
    obs = obs.reindex(ids) if len(obs) else pd.DataFrame(index=ids)
    visible = {r: (obs[c].to_numpy(float) if c in obs else np.full(n, np.nan))
               for r, c in COL_VISIBLE.items()}
    ranges = {w.label: visible_range(0.5 * (w.wn_start + w.wn_stop)) for w in windows or ()}
    time_utc = (pd.DatetimeIndex(pd.to_datetime(obs[COL_TIME_UTC], format="ISO8601",
                                                errors="coerce", utc=True))
                if COL_TIME_UTC in obs else pd.DatetimeIndex([pd.NaT] * n))
    notes: list[str] = []
    reference = settings.reference or ("SO2" if "SO2" in comp.gases else None)
    if reference is not None and reference not in comp.gases:
        raise PlumeIRError(f"Xgas reference {reference!r} is not a target gas of the series "
                           f"(gases: {comp.gases})")
    if reference is None:
        plume = plume_err = np.full(n, np.nan)
        oop = np.zeros(n, dtype=bool)
        notes.append("no plume reference gas (SO2 is not a target): no out-of-plume "
                     "selection, no background")
    else:
        plume, plume_err = comp.column(reference)
        with np.errstate(invalid="ignore"):
            oop = np.isfinite(plume) & (plume < settings.plume_sigma * plume_err)
            if settings.plume_max is not None:
                oop &= plume < settings.plume_max
        if not oop.any():
            notes.append(f"no spectrum out of plume ({reference} ≥ "
                         f"{settings.plume_sigma:g}σ everywhere"
                         + (f" or ≥ {settings.plume_max:.3g}" if settings.plume_max else "")
                         + f"; {reference} {np.nanmin(plume):.3g}-{np.nanmax(plume):.3g}): "
                         "no background, no ΔX: a total-column gas's series line then "
                         "carries the ambient column's drift; the pooled ratio "
                         "(plumeIR analyse --pooled) does not")

    t = comp.seconds()
    rows = df[(df[COL_KIND] == "GAS_ATM") & df[COL_DRY_AIR].notna()]
    traces = []
    for (window, param), g in rows.groupby([COL_WINDOW, COL_PARAM], sort=False):
        vr = ranges.get(str(window), "mir")
        sunny = ~(visible[vr] < settings.min_visible)  # NaN passes
        x = _per_spectrum(g, COL_XGAS, ids).astype(float)
        e = _per_spectrum(g, COL_XGAS_ERR, ids).astype(float)
        ok = (_per_spectrum(g, COL_SUCCESS, ids) == True) & np.isfinite(x) & sunny  # noqa: E712
        gas = str(g[COL_SPECIES].iloc[0]).removesuffix(DUAL_ATM_SUFFIX)
        if oop.any():
            bg, be, extra = _fit_background(t, x, e, oop & ok, comp.segment,
                                            settings.degree, f"X{gas} ({window})")
            notes += extra
        else:
            bg = be = np.full(n, np.nan)
        traces.append(XgasTrace(
            gas=gas, parameter=str(param), window=str(window),
            target=bool(g[COL_TARGET].any()), xgas=x, xgas_err=e,
            dry_air=_per_spectrum(g, COL_DRY_AIR, ids).astype(float),
            airmass=_per_spectrum(g, COL_AIRMASS, ids).astype(float),
            scd=_per_spectrum(g, COL_SCD, ids).astype(float), visible=visible[vr],
            visible_range=vr, valid=ok,
            background=bg, background_err=be))
    for note in notes:
        logger.info("%s", note)
    return XgasTable(spectrum_id=np.asarray(ids, dtype=str), time=comp.time,
                     time_utc=time_utc, segment=comp.segment, visible=visible,
                     reference=reference, plume=plume, plume_err=plume_err,
                     out_of_plume=oop, traces=tuple(traces), settings=settings,
                     notes=tuple(notes))


def apply_xgas(comp: CompositionTable, xt: XgasTable) -> CompositionTable:
    """
    The composition table with Xgas's selection and background applied to
    every ambient target gas (a total column) that has Xgas.

    - **Mask:** the gas is invalid wherever its Xgas is (failed fit, or less
      of the sun visible than ``min_visible``).  A partly covered sun lowers
      every column by a common factor (1-4% at visible fraction 0.5-0.7):
      harmless for a ratio of two plume gases, which it scales alike, but
      for a total column a 2% loss is ~3e20 molec cm⁻² of CO2 against a
      plume of ~1e19, so it would dominate the scatter of any ratio
      (measured on the synthetic series of ``test/test_xgas.py``: CO2/SO2 861
      by ODR on the excess and 11 434 pooled, against a true 5).
    - **Airmass:** the column becomes ``SCD − X̄·C_dry·m``, ``X̄`` the median
      valid Xgas of the series.  The ambient slant column follows the airmass
      ``m`` within every window, which an intercept per window (the pooled
      ratio) cannot follow: on the synthetic series (+0.1 airmass per hour)
      the pooled CO2/SO2 read 45 ± 40 for a true 5; on solar set 5
      (elevation 28.1-30.7°) the CO2 slant column moves ~6e19 molec cm⁻² in
      2 minutes, more than a plume's.  Subtracting a column proportional to
      ``m`` leaves the plume's slant excess, and every slope, unchanged.
    - **Background** (strategy ``xgas``), where the gas has one:
      ``(X_bg − X̄)·C_dry·m`` in the same terms, so that ``excess`` columns
      are ``ΔSCD``.

    Plume gases and gases without Xgas are left as they are.
    """
    raw = comp.raw.copy()
    bkg, bkg_err = comp.background.copy(), comp.background_error.copy()
    valid, strategy = comp.valid.copy(), dict(comp.strategy)
    for g in comp.gases:
        try:
            s = xt.get(g, comp.window.get(g))
        except KeyError:
            continue
        if not s.target:
            continue
        valid[g] = valid[g].to_numpy(bool) & s.valid
        x, _ = s.values()
        if not np.isfinite(x).any():
            continue
        level = 1e-6 * float(np.nanmedian(x)) * s.dry_air * s.airmass
        raw[g] = raw[g].to_numpy(float) - level
        if s.has_background:
            b, be = s.background_scd()
            bkg[g], bkg_err[g], strategy[g] = b - level, be, "xgas"
    return replace(comp, raw=raw, background=bkg, background_error=bkg_err, valid=valid,
                   strategy=strategy)


def write_xgas(xt: XgasTable, out_dir: str | Path) -> Path:
    """Write :meth:`XgasTable.to_frame` as ``xgas.csv``; returns its path."""
    path = Path(out_dir) / XGAS_NAME
    xt.to_frame().to_csv(path, index=False, float_format="%.8g")
    return path


def xgas_summary(xt: XgasTable) -> list[str]:
    """Lines for ``analysis.txt``: Xgas medians, out-of-plume count, backgrounds, ΔX."""
    st = xt.settings
    lines = [""]
    for r in dict.fromkeys(s.visible_range for s in xt.traces):
        n_sun = int(np.sum(~(xt.visible[r] < st.min_visible)))
        lines.append(f"Xgas            {n_sun} of {len(xt)} spectra with visible fraction "
                     f"({r.upper()}) ≥ {st.min_visible:g}")
    if xt.reference is not None:
        lines.append(f"out of plume    {int(xt.out_of_plume.sum())} spectra ({xt.reference} "
                     f"< {st.plume_sigma:g}σ" + (f", < {st.plume_max:.3g}" if st.plume_max
                                                 else "") + ")")
    lines.append(f"background      polynomial of degree {st.degree} in time per segment, "
                 f"from ≥ {MIN_BACKGROUND_POINTS} out-of-plume spectra")
    lines += ["", "Xgas            median      5-95%                 ΔX median   ΔX max     "
              "  unit"]
    for s in xt.traces:
        x, _ = s.values()
        if not np.isfinite(x).any():
            continue
        scale, unit = (1e3, "ppb") if np.nanmedian(x) < 10.0 else (1.0, "ppm")
        q = np.nanpercentile(x, [5, 50, 95]) * scale
        if s.has_background:
            d, _ = s.delta()
            dm, dx = f"{np.nanmedian(d) * scale:.4g}", f"{np.nanmax(d) * scale:.4g}"
        else:
            dm = dx = "n/a"
        mark = "*" if s.target else " "
        spread = f"{q[0]:.5g} - {q[2]:.5g}"
        lines.append(f"  {s.label + mark:<14}{q[1]:<12.5g}{spread:<22}{dm:<12}{dx:<12}{unit}")
    lines.append("                (* target; H2O's ambient column varies by itself, "
                 "so its ΔX is rarely the plume's)")
    for note in xt.notes:
        lines.append(f"note            {note}")
    return lines
