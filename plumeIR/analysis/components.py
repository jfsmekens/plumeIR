"""
Plume composition from every gas at once, with no reference gas.

A ratio to SO2 treats SO2 as a clean reference.  Here every gas is
treated alike: a composition table's columns are fitted by a weighted
rank-k model (:func:`plumeIR.analysis.mlpca.fit_components`), each
spectrum's vector being offsets plus ``Σ_k t_ik · v_k``: ``v_k`` a source's
composition, ``t_ik`` how much of it spectrum ``i`` holds.  Offsets per
window (``intercept='window'``, a background that drifts slowly, as on the
validation series — §5, "Window slopes against the run line"), per series or
segment (``'group'``), or none (``'none'``, background-removed columns).
Errors are weighted with their correlation between species fitted in one
spectral window (``CompositionTable.error_correlation``; on the emission
series H2SO4_aq and ASH at a median −0.71).

Rank 1 gives the composition of the single source; its ratios can be quoted
against any gas, and no gas's errors are privileged.  For rank ≥ 2 the
sources are determined only up to a rotation within the fitted subspace
(the factorisation with non-negativity that resolves it is §4.3); what
rank ≥ 2 gives here is how much of the scatter a further source explains
(:func:`rank_table`).

Aerosols are kept out of the gas fit (developer, 2026-12-12): they are a
by-product, condensed in the plume from plume and ambient H2O, so they take
in water from outside the gas mixture, and in the fit they would inform the
gas scores and count as sources of their own.  Each aerosol gets its own
ODR line against the reference instead, from which its ratio and mass
fraction follow (:func:`_split_fit`).  On the layer example, adding the two
aerosols to the fit had moved the gas ratios by ≤ 0.3% and the molar
fractions not at all.

Errors (revised 2026-12-12, developer): formal, from the curvature of the
fit's χ² in the ratios with every spectrum's score and the offsets profiled
out (:func:`plumeIR.analysis.mlpca.ratio_covariance`), and propagated to the
fractions.  Each species' errors are first scaled by the square root of its
own reduced χ² in the fit, where above 1 (:func:`species_scatter`), as an
ODR error is by √MSWD: one scale for the whole fit (its reduced χ²) would
spread one species' excess scatter over the others (layer example: reduced
χ² 6.9 overall, HCl 22, HF 0.97, each near its series line's MSWD; the
all-gas errors are then 0.95-1.08 of the series lines').  With honest
errors, for two gases, they are the ODR's; 200 synthetic series of four
gases: scatter / error 1.00-1.01, 1σ coverage 0.67-0.70.
A block jackknife over windows (or contiguous blocks) is an option
(``jackknife``); it was the default until then, and like the pooled ratio
it counts a composition that changes along the series as error.

:func:`moving_composition` gives the rank-1 composition in a window around
every spectrum, the multi-gas form of
:func:`~plumeIR.analysis.ratios.moving_ratio`.
"""

from __future__ import annotations

import logging
import warnings
from dataclasses import dataclass, field

import numpy as np
import pandas as pd

from plumeIR.analysis.data import CompositionTable, is_mass_only, mass_factor
from plumeIR.analysis.mlpca import (
    INTERCEPTS, ComponentFit, fit_components, fit_offsets, ratio_covariance,
)
from plumeIR.analysis.ratios import (
    MIN_POINTS, PLACEMENTS, _check_window, _window_bounds, window_labels,
)
from plumeIR.constants import POSSIBLE_AEROSOLS
from plumeIR.exceptions import InsufficientDataError, PlumeIRError

logger = logging.getLogger(__name__)

#: Re-exported: the engine lives in :mod:`plumeIR.analysis.mlpca`.
__all__ = ["INTERCEPTS", "ComponentFit", "Composition", "MovingComposition", "composition",
           "fit_components", "moving_composition", "normalised_residuals", "rank_table",
           "species_scatter"]

#: Contiguous blocks for the jackknife when the offsets are not per window.
JACKKNIFE_BLOCKS = 20

# =============================================================================
# On a composition table
# =============================================================================

def _jackknife_err(reps: np.ndarray) -> np.ndarray:
    """Block-jackknife standard error over the first axis of ``reps``."""
    b = reps.shape[0]
    return np.sqrt((b - 1) / b * np.sum((reps - reps.mean(axis=0)) ** 2, axis=0))


def _derive(loadings: np.ndarray, species: list[str], r: int
            ) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
    """
    Ratios, molar fractions and mass fractions from rank-1 loadings.

    ``loadings`` (last axis one per species) are in each column's own unit:
    molec cm⁻² per unit score for a gas and for an aerosol's acid or water,
    g m⁻² for a mass-only aerosol.  Ratios to the reference gas ``r`` are
    molar (mol mol⁻¹), by mass (g g⁻¹) only for a mass-only aerosol.  Molar
    fractions are over the gases only (NaN for every aerosol: another
    phase); mass fractions over every species, an acid aerosol by its acid
    mass.
    """
    k = np.array([mass_factor(g) for g in species])
    aero = np.array([g in POSSIBLE_AEROSOLS for g in species])
    mass_only = np.array([is_mass_only(g) for g in species])
    m = loadings * k
    ref, ref_m = loadings[..., r:r + 1], m[..., r:r + 1]
    with np.errstate(invalid="ignore", divide="ignore"):
        ratio = np.where(mass_only, m / ref_m, loadings / ref)
        gas = np.where(aero, 0.0, loadings)
        frac = np.where(aero, np.nan, gas / np.sum(gas, axis=-1, keepdims=True))
        mfrac = m / np.sum(m, axis=-1, keepdims=True)
    return ratio, frac, mfrac


def species_scatter(X: np.ndarray, E: np.ndarray, fit: ComponentFit,
                    groups: np.ndarray | None = None) -> np.ndarray:
    """
    Each species' reduced χ² in a rank-1 fit: its squared normalised
    residuals over its own degrees of freedom.

    A spectrum's score takes one degree of freedom, shared among the species
    by their leverage ``h_ij = w_ij v_j² / Σ_l w_il v_l²`` (``w`` the
    weights, ``v`` the loadings); each species also spends one per offset
    group and one on its loading.  An equal share of the fit's degrees of
    freedom is wrong by up to a factor 2 (synthetic, honest errors: 0.57-1.35
    by species).  Errors correlated between species count as independent
    here; the value scales each species' errors, it does not test the fit.

    Parameters
    ----------
    X, E : numpy.ndarray
        As given to :func:`fit_components` for ``fit``.
    fit : ComponentFit
        Rank 1.
    groups : numpy.ndarray or None
        As given to :func:`fit_components`; needed unless the fit has no
        offsets.

    Returns
    -------
    numpy.ndarray
        Shape ``(p,)``; NaN for a species with no degree of freedom left.

    Raises
    ------
    PlumeIRError
        For a fit of rank other than 1.
    """
    if fit.rank != 1:
        raise PlumeIRError(f"species_scatter needs a rank-1 fit, got rank {fit.rank}")
    used = fit.used
    Xu, Eu = X[used], E[used]
    R = (Xu - fit.offsets[used] - fit.scores[used] @ fit.loadings.T) / Eu
    ok = np.isfinite(R)
    w = np.where(ok, 1.0 / np.where(ok, Eu, 1.0) ** 2, 0.0)
    wv = w * fit.loadings[:, 0] ** 2
    with np.errstate(invalid="ignore", divide="ignore"):
        h = wv / wv.sum(axis=1, keepdims=True)
    if fit.intercept == "none":
        n_groups = 0
    elif groups is None:
        raise PlumeIRError(f"intercept={fit.intercept!r} needs groups")
    else:
        n_groups = np.unique(np.asarray(groups)[used]).size
    dof = np.where(ok, 1.0 - np.nan_to_num(h), 0.0).sum(axis=0) - n_groups - 1
    with np.errstate(invalid="ignore", divide="ignore"):
        return np.where(dof > 0, np.where(ok, R, 0.0).__pow__(2).sum(axis=0) / dof, np.nan)


def _split_fit(X: np.ndarray, E: np.ndarray, C: np.ndarray | None, groups: np.ndarray | None,
               intercept: str, species: list[str], r: int, *, init: np.ndarray | None = None,
               errors: bool = True) -> tuple[np.ndarray, np.ndarray, np.ndarray, ComponentFit | None]:
    """
    Ratios to the reference: the gases from one rank-1 fit, each aerosol
    from its own line against the reference.

    Aerosols are a by-product, condensed in the plume from plume and ambient
    H2O (developer, 2026-12-12): they take in water from outside the gas
    mixture, so they are kept out of the gas fit, whose scores they would
    otherwise inform.  An aerosol's line is the rank-1 fit of the pair
    (reference, aerosol) with the same offsets: the ODR line, with its
    error.

    Parameters
    ----------
    X, E : numpy.ndarray
        Columns of ``species``, column units.
    C : numpy.ndarray or None
        Per-row error correlation between ``species``, ``(n, p, p)``.
    groups, intercept
        As for :func:`~plumeIR.analysis.mlpca.fit_components`.
    species : list of str
    r : int
        Index of the reference gas in ``species``.
    init : numpy.ndarray or None
        Starting loadings of the gas fit.
    errors : bool
        Also the covariance and the scatter (not needed by a jackknife copy).

    Returns
    -------
    rho : numpy.ndarray
        Loading ratios to the reference, column units, ``(p,)``; NaN for an
        aerosol whose line failed.
    cov : numpy.ndarray
        Their covariance, ``(p, p)``: the gas block from
        :func:`~plumeIR.analysis.mlpca.ratio_covariance` with each gas's
        errors scaled by √ its reduced χ² above 1 (:func:`species_scatter`),
        an aerosol's variance from its line, √MSWD-scaled above 1; aerosols
        uncorrelated with the rest.
    scatter : numpy.ndarray
        Each gas's reduced χ² in the gas fit, each aerosol's line MSWD.
    fit : ComponentFit or None
        The gas fit; ``None`` with the reference the only gas.
    """
    p = len(species)
    gi = [j for j, g in enumerate(species) if g not in POSSIBLE_AEROSOLS]
    ai = [j for j in range(p) if j not in gi]
    rg = gi.index(r)
    rho = np.full(p, np.nan)
    rho[r] = 1.0
    cov = np.zeros((p, p))
    scatter = np.full(p, np.nan)
    fit = None

    def sub_corr(cols: list[int]) -> np.ndarray | None:
        return None if C is None else C[:, cols][:, :, cols]

    if len(gi) >= 2:
        Cg = sub_corr(gi)
        fit = fit_components(X[:, gi], E[:, gi], 1, groups=groups,
                             gases=[species[j] for j in gi], intercept=intercept,
                             init=init, corr=Cg)
        v = fit.loadings[:, 0]
        rho[gi] = v / v[rg]
        if errors:
            s = species_scatter(X[:, gi], E[:, gi], fit, groups)
            k = np.sqrt(np.fmax(np.nan_to_num(s, nan=1.0), 1.0))
            _, cg = ratio_covariance(X[:, gi], E[:, gi] * k, fit, rg, groups=groups, corr=Cg)
            cov[np.ix_(gi, gi)] = cg
            scatter[gi] = s
    for j in ai:
        cols = [r, j]
        Cp = sub_corr(cols)
        try:
            f2 = fit_components(X[:, cols], E[:, cols], 1, groups=groups, intercept=intercept,
                                corr=Cp)
            rho[j] = f2.loadings[1, 0] / f2.loadings[0, 0]
            if errors:
                _, c2 = ratio_covariance(X[:, cols], E[:, cols], f2, 0, groups=groups, corr=Cp)
                cov[j, j] = c2[1, 1] * max(f2.reduced_chi2, 1.0)
                scatter[j] = f2.reduced_chi2
        except PlumeIRError as e:
            logger.debug("aerosol %s: no line against %s (%s)", species[j], species[r], e)
            rho[j] = np.nan
    return rho, cov, scatter, fit


def _propagate(rho: np.ndarray, cov: np.ndarray, species: list[str], r: int) -> dict:
    """
    Ratios, fractions and their errors from loading ratios and their
    covariance, by the Jacobian of :func:`_derive` (central differences),
    so the fractions, correlated through their sum, keep their covariance.

    Returns
    -------
    dict
        ``ratio``, ``frac``, ``mfrac``, ``ratio_err``, ``frac_err``,
        ``mfrac_err`` (each ``(p,)``) and ``frac_cov``, ``mfrac_cov`` (each
        ``(p, p)``); NaN where undefined (an aerosol's molar fraction).
    """
    p = len(species)
    ratio, frac, mfrac = _derive(rho, species, r)
    J = np.zeros((3, p, p))
    for j in range(p):
        if j == r:
            continue
        # in the column's own unit (an ash loading ratio is ~1e-23): scaled
        # to the value or its error, never an absolute floor
        h = 1e-6 * max(abs(rho[j]), np.sqrt(abs(cov[j, j])))
        if not np.isfinite(h) or h == 0:
            continue
        up, down = rho.copy(), rho.copy()
        up[j] += h
        down[j] -= h
        J[:, :, j] = (np.array(_derive(up, species, r)) - np.array(_derive(down, species, r))) / (2 * h)
    out = np.einsum("kij,jl,kml->kim", J, cov, J)
    with np.errstate(invalid="ignore"):
        err = np.sqrt(np.einsum("kii->ki", out))
    err[np.einsum("kii->ki", out) < 0] = np.nan
    return dict(ratio=ratio, frac=frac, mfrac=mfrac, ratio_err=err[0], frac_err=err[1],
                mfrac_err=err[2], frac_cov=out[1], mfrac_cov=out[2])


def _check_species(comp: CompositionTable, species: list[str] | None,
                   reference: str | None) -> tuple[list[str], str]:
    """The species of a composition (every one by default) and its reference gas."""
    species = list(comp.species) if species is None else list(species)
    if len(species) < 2:
        raise PlumeIRError(f"a composition needs at least two species, got {species}")
    gases = [g for g in species if g not in POSSIBLE_AEROSOLS]
    if reference is None:
        reference = "SO2" if "SO2" in gases else (gases[0] if gases else None)
    if reference not in gases:
        raise PlumeIRError(f"reference {reference!r} must be a gas among {species}")
    return species, reference


def _matrix(comp: CompositionTable, gases: list[str], excess: bool) -> tuple[np.ndarray, np.ndarray]:
    cols = [comp.column(gas, excess) for gas in gases]
    return np.column_stack([c[0] for c in cols]), np.column_stack([c[1] for c in cols])


def _corr_matrix(comp: CompositionTable, gases: list[str], excess: bool) -> np.ndarray | None:
    """
    Per-spectrum error correlation between the gases, ``(n, p, p)``, from
    the table (:meth:`CompositionTable.error_correlation`); ``None`` when
    every pair is independent.
    """
    p = len(gases)
    C = np.broadcast_to(np.eye(p), (len(comp), p, p)).copy()
    any_pair = False
    for a in range(p):
        for b in range(a + 1, p):
            r = comp.error_correlation(gases[a], gases[b], excess)
            if np.any(r):
                C[:, a, b] = C[:, b, a] = r
                any_pair = True
    return C if any_pair else None


def _groups(comp: CompositionTable, intercept: str, width: float, unit: str,
            by: str) -> np.ndarray | None:
    if intercept == "window":
        return window_labels(comp, width, unit=unit)
    if intercept == "group":
        key = comp.series if by == "series" else comp.segment
        return pd.factorize(key)[0]
    return None


def _thin_windows(groups: np.ndarray | None, X: np.ndarray, min_points: int) -> np.ndarray:
    """
    Rows whose window holds at least ``min_points`` spectra with every gas valid.

    Raises
    ------
    InsufficientDataError
        When no row is left: no window holds ``min_points`` such spectra.
    """
    ok = np.isfinite(X).all(axis=1)
    keep = ok
    if groups is not None:
        labels, counts = np.unique(groups[ok], return_counts=True)
        keep = ok & np.isin(groups, labels[counts >= min_points])
    if not keep.any():
        raise InsufficientDataError(
            f"{int(ok.sum())} of {X.shape[0]} spectra have every gas valid, and no "
            f"window holds the {min_points} a composition fit needs")
    return keep


@dataclass(frozen=True)
class Composition:
    """
    Single-source composition of a table, from a rank-1 fit, with formal
    errors (and, when asked for, block-jackknife errors).

    Attributes
    ----------
    reference : str
        Gas the ratios are quoted against (presentation only: the gas fit
        treats every gas alike).
    ratios : pandas.DataFrame
        Indexed by gas: ``ratio`` (to ``reference``), ``ratio_err``
        (formal; each species' errors scaled by √ its reduced χ² above 1),
        ``unit``, ``fraction``
        (molar fraction of the gases considered; they sum to 1),
        ``fraction_err``, ``mass_fraction``, ``mass_fraction_err`` (formal,
        propagated with the fractions' covariance through their sum),
        ``scatter`` (a gas's reduced χ² in the gas fit,
        :func:`species_scatter`, 1 where it follows the mixture; an
        aerosol's line MSWD against the reference); with
        ``jackknife`` also ``ratio_err_jk``, ``fraction_err_jk``,
        ``mass_fraction_err_jk`` and ``n_blocks``.
    fit : ComponentFit or None
        The rank-1 fit of the gases (aerosols are fitted each against the
        reference, :func:`_split_fit`); ``None`` with one gas.
    """
    reference: str
    ratios:    pd.DataFrame
    fit:       ComponentFit | None = field(repr=False)


def composition(
    comp: CompositionTable,
    gases: list[str] | None = None,
    *,
    reference: str | None = None,
    intercept: str = "group",
    width: float = 2.0,
    unit: str = "minutes",
    by: str = "series",
    excess: bool = False,
    min_points: int = MIN_POINTS,
    jackknife: bool = False,
) -> Composition:
    """
    The composition of a single source, from every gas at once.

    Parameters
    ----------
    comp : CompositionTable
    gases : list of str or None
        Every gas of the table when ``None``.
    reference : str or None
        Gas to quote ratios against; SO2 when present, else the first gas.
    intercept : {'group', 'window', 'none'}
        Offsets per series or segment (``by``; the form of a single ODR
        line, the default since 2026-12-12), per window of ``width`` (a
        background that drifts slowly; the multi-gas form of
        :func:`~plumeIR.analysis.ratios.pooled_ratio`), or none (``excess``
        columns, a line through the background).
    width, unit
        Windows for ``intercept='window'``.
    by : {'series', 'segment'}
        Groups for ``intercept='group'``.
    excess : bool
        Background-removed columns; with ``intercept='none'`` it should be
        True.
    min_points : int
        Windows with fewer spectra (every gas valid) are left out.
    jackknife : bool
        Also the block-jackknife errors (a fit per block: per window, or
        :data:`JACKKNIFE_BLOCKS` contiguous blocks).

    Returns
    -------
    Composition

    Raises
    ------
    PlumeIRError
        For fewer than two gases, an unknown reference, or a failed fit.
    """
    gases, reference = _check_species(comp, gases, reference)
    if by not in ("series", "segment"):
        raise PlumeIRError(f"by must be 'series' or 'segment', got {by!r}")
    X, E = _matrix(comp, gases, excess)
    C = _corr_matrix(comp, gases, excess)
    groups = _groups(comp, intercept, width, unit, by)
    gi = [j for j, g in enumerate(gases) if g not in POSSIBLE_AEROSOLS]
    keep = _thin_windows(groups, X[:, gi], min_points)
    X, E = np.where(keep[:, None], X, np.nan), np.where(keep[:, None], E, np.nan)
    r = gases.index(reference)
    rho, cov, scatter, fit = _split_fit(X, E, C, groups, intercept, gases, r)
    formal = _propagate(rho, cov, gases, r)
    ratio, frac, mfrac = formal["ratio"], formal["frac"], formal["mfrac"]
    err = np.full(len(gases), np.nan)
    frac_err = np.full(len(gases), np.nan)
    mfrac_err = np.full(len(gases), np.nan)
    n_blocks = 0
    if jackknife:
        if intercept == "window":
            blocks = np.where(keep, groups, -1)
        else:
            idx = np.flatnonzero(keep)
            blocks = np.full(len(comp), -1)
            blocks[idx] = np.arange(idx.size) * JACKKNIFE_BLOCKS // max(idx.size, 1)
        labels = np.unique(blocks[blocks >= 0])
        n_blocks = labels.size
        if n_blocks >= 3:
            reps = []
            for lab in labels:
                drop = blocks == lab
                rep, *_ = _split_fit(np.where(drop[:, None], np.nan, X), E, C, groups,
                                     intercept, gases, r,
                                     init=None if fit is None else fit.loadings, errors=False)
                reps.append(rep)
            r_rep, f_rep, m_rep = _derive(np.array(reps), gases, r)
            err, frac_err, mfrac_err = (_jackknife_err(r_rep), _jackknife_err(f_rep),
                                        _jackknife_err(m_rep))
    table = pd.DataFrame({"ratio": ratio, "ratio_err": formal["ratio_err"],
                          "unit": ["g/g" if is_mass_only(g) else "mol/mol" for g in gases],
                          "fraction": frac, "fraction_err": formal["frac_err"],
                          "mass_fraction": mfrac, "mass_fraction_err": formal["mfrac_err"],
                          "scatter": scatter},
                         index=pd.Index(gases, name="gas"))
    if jackknife:
        table = table.assign(ratio_err_jk=err, fraction_err_jk=frac_err,
                             mass_fraction_err_jk=mfrac_err, n_blocks=n_blocks)
    return Composition(reference=reference, ratios=table, fit=fit)


def rank_table(
    comp: CompositionTable,
    gases: list[str] | None = None,
    *,
    intercept: str = "group",
    width: float = 2.0,
    unit: str = "minutes",
    by: str = "series",
    excess: bool = False,
    min_points: int = MIN_POINTS,
) -> pd.DataFrame:
    """
    How much of the scatter each further component explains.

    For every rank from 1 to ``n_gases − 1``: ``chi2``, ``dof``,
    ``reduced_chi2`` and ``delta_chi2`` (the drop from the rank below; for
    rank 1, from the offsets alone, rank 0).  Under pure noise a further
    component lowers ``chi2`` by about its added parameters
    (``delta_dof``); a drop far larger says the data hold another source,
    or a systematic error with a direction of its own.  With errors that
    understate the scatter (MSWD ≫ 1) compare drops relative to each other,
    not to 1.

    Parameters
    ----------
    As for :func:`composition`.

    Returns
    -------
    pandas.DataFrame
        Indexed by rank (0 … n_gases − 1).
    """
    gases = list(comp.species) if gases is None else list(gases)
    X, E = _matrix(comp, gases, excess)
    C = _corr_matrix(comp, gases, excess)
    groups = _groups(comp, intercept, width, unit, by)
    keep = _thin_windows(groups, X, min_points)
    X, E = np.where(keep[:, None], X, np.nan), np.where(keep[:, None], E, np.nan)
    rows = {}
    S0, dof0 = fit_offsets(X, E, groups=groups, intercept=intercept, corr=C)
    rows[0] = dict(chi2=S0, dof=dof0)
    for k in range(1, len(gases)):
        f = fit_components(X, E, k, groups=groups, gases=gases, intercept=intercept, corr=C)
        rows[k] = dict(chi2=f.chi2, dof=f.dof)
    df = pd.DataFrame.from_dict(rows, orient="index")
    df.index.name = "rank"
    df["reduced_chi2"] = df.chi2 / df.dof
    df["delta_chi2"] = -df.chi2.diff()
    df["delta_dof"] = -df.dof.diff()
    return df


#: Contiguous blocks for the jackknife inside each moving window.
WINDOW_JACKKNIFE_BLOCKS = 8


@dataclass(frozen=True)
class MovingComposition:
    """
    Rank-1 composition in a moving window around every spectrum.

    Attributes
    ----------
    gases : list of str
    reference : str
    width : float
    unit, placement : str
    excess : bool
    table : pandas.DataFrame
        One row per spectrum of the composition table (same order):
        ``time``, ``series``, ``segment``, ``n`` (spectra in the window with
        every gas valid), ``reduced_chi2``, and per gas ``<gas>`` (ratio to
        the reference), ``<gas>_err`` (formal, as :func:`composition`'s;
        the window's block jackknife with ``jackknife_blocks``),
        ``<gas>_frac`` and ``<gas>_frac_err`` (molar fraction of the gases
        considered), ``<gas>_mfrac`` and ``<gas>_mfrac_err`` (by mass).
        NaN where the window held fewer than ``min_points`` spectra or the
        fit failed.
    replicates, mass_replicates : numpy.ndarray or None
        With ``jackknife_blocks``: the jackknife copies of the fractions,
        shape ``(n_spectra, n_blocks, n_gases)``, from which the error of a
        sum of fractions (:meth:`cumulative_fraction`) is computed; ``None``
        otherwise.
    covariance, mass_covariance : numpy.ndarray or None
        Without the jackknife: each window's formal covariance of the
        fractions, shape ``(n_spectra, n_gases, n_gases)``, from which the
        error of a sum is propagated.
    """
    gases:      list
    reference:  str
    width:      float
    unit:       str
    placement:  str
    excess:     bool
    table:      pd.DataFrame = field(repr=False)
    replicates: np.ndarray | None = field(default=None, repr=False)
    mass_replicates: np.ndarray | None = field(default=None, repr=False)
    covariance: np.ndarray | None = field(default=None, repr=False)
    mass_covariance: np.ndarray | None = field(default=None, repr=False)

    @property
    def molar_species(self) -> list[str]:
        """The gases: the species a molar fraction is defined for."""
        return [g for g in self.gases if g not in POSSIBLE_AEROSOLS]

    def ratio(self, gas: str) -> tuple[np.ndarray, np.ndarray]:
        """``(ratio, error)`` of ``gas`` to the reference, per spectrum."""
        if gas not in self.gases:
            raise KeyError(f"{gas} is not among {self.gases}")
        return self.table[gas].to_numpy(float), self.table[f"{gas}_err"].to_numpy(float)

    def fraction(self, gas: str, mass: bool = False) -> tuple[np.ndarray, np.ndarray]:
        """
        ``(fraction, error)`` of ``gas`` per spectrum: molar among the gases
        (NaN for an aerosol), or with ``mass`` by mass among every species.
        """
        if gas not in self.gases:
            raise KeyError(f"{gas} is not among {self.gases}")
        key = "mfrac" if mass else "frac"
        return (self.table[f"{gas}_{key}"].to_numpy(float),
                self.table[f"{gas}_{key}_err"].to_numpy(float))

    def cumulative_fraction(self, order: list[str],
                            mass: bool = False) -> tuple[np.ndarray, np.ndarray]:
        """
        Fractions summed in ``order``, with their errors.

        The k-th column is the sum of the first k+1 gases of ``order``: the
        upper edge of the k-th band of a stacked plot.  Its error is
        propagated from the fractions' covariance, or comes from the
        jackknife copies of that sum, since the fractions are correlated
        (they sum to 1; the last column is 1 with no error).

        Parameters
        ----------
        order : list of str
            Bottom to top: every gas (molar), or every species (``mass``).
        mass : bool
            Mass fractions over every species instead of molar fractions
            over the gases.

        Returns
        -------
        cumulative, error : numpy.ndarray
            Shape ``(n_spectra, n_gases)``; NaN errors where a window has
            no covariance (or jackknife copies).

        Raises
        ------
        KeyError
            When ``order`` is not a permutation of the gases.
        """
        members = self.gases if mass else self.molar_species
        if sorted(order) != sorted(members):
            raise KeyError(f"order {order} must hold every one of {members} once")
        idx = [self.gases.index(g) for g in order]
        key = "mfrac" if mass else "frac"
        F = np.column_stack([self.table[f"{g}_{key}"].to_numpy(float) for g in order])
        cum = np.cumsum(F, axis=1)
        err = np.full_like(cum, np.nan)
        source = self.mass_replicates if mass else self.replicates
        cov = self.mass_covariance if mass else self.covariance
        if cov is not None:
            # a sum of the first k+1: aᵀ Σ a with a the indicator of those
            sub_cov = cov[:, idx][:, :, idx]
            A = np.tril(np.ones((len(idx), len(idx))))      # row k: first k+1
            with np.errstate(invalid="ignore"):
                var = np.einsum("kj,njl,kl->nk", A, sub_cov, A)
                err = np.sqrt(np.clip(var, 0.0, None))
            err[:, -1] = np.where(np.isfinite(err[:, -1]), 0.0, np.nan)
        elif source is not None:
            reps = np.cumsum(source[:, :, idx], axis=2)      # (n, B, p)
            b = np.sum(np.isfinite(reps[:, :, 0]), axis=1)
            # spectra with no valid copy (b = 0) get NaN, set below
            with warnings.catch_warnings():
                warnings.simplefilter("ignore", RuntimeWarning)
                mean = np.nanmean(reps, axis=1, keepdims=True) if reps.size else reps
            with np.errstate(invalid="ignore", divide="ignore"):
                err = np.sqrt((b - 1)[:, None] / b[:, None]
                              * np.nansum((reps - mean) ** 2, axis=1))
            err[b < 3] = np.nan
        return cum, err


def moving_composition(
    comp: CompositionTable,
    width: float,
    gases: list[str] | None = None,
    *,
    reference: str | None = None,
    unit: str = "minutes",
    placement: str = "centred",
    excess: bool = False,
    min_points: int = MIN_POINTS,
    jackknife_blocks: int = 0,
) -> MovingComposition:
    """
    The rank-1 composition of every gas, in a window around each spectrum.

    Each window gets its own offset per gas (a background constant within
    the window), as :func:`~plumeIR.analysis.ratios.moving_ratio` does for
    one pair; for two gases the ratios are that function's slopes.  Windows
    never cross an acquisition segment.

    Parameters
    ----------
    comp : CompositionTable
    width : float
        Window width, in ``unit``.
    gases : list of str or None
        Every gas of the table when ``None``.
    reference : str or None
        Gas the ratios are quoted against; SO2 when present, else the first.
    unit : {'minutes', 'spectra'}
    placement : {'centred', 'trailing'}
        Centred for a finished series, trailing for live processing.
    excess : bool
        Background-removed columns (changes only the offsets).
    min_points : int
        Fewest spectra with every gas valid for a window's fit.
    jackknife_blocks : int
        Contiguous blocks for a jackknife error inside each window, in place
        of the formal one (:data:`WINDOW_JACKKNIFE_BLOCKS` was the default
        until 2026-12-12); 0, the default, for formal errors.

    Returns
    -------
    MovingComposition

    Raises
    ------
    PlumeIRError
        For invalid window arguments, fewer than two gases or an unknown
        reference.
    """
    gases, reference = _check_species(comp, gases, reference)
    if placement not in PLACEMENTS:
        raise PlumeIRError(f"placement must be one of {PLACEMENTS}, got {placement!r}")
    by_count, seconds = _check_window(comp, width, unit, placement)
    X, E = _matrix(comp, gases, excess)
    C = _corr_matrix(comp, gases, excess)
    gi = [j for j, g in enumerate(gases) if g not in POSSIBLE_AEROSOLS]
    ok = (np.isfinite(X[:, gi]) & np.isfinite(E[:, gi]) & (E[:, gi] > 0)).all(axis=1)
    r = gases.index(reference)
    p = len(gases)
    ratio = np.full((len(comp), p), np.nan)
    err = np.full((len(comp), p), np.nan)
    frac = np.full((len(comp), p), np.nan)
    mfrac = np.full((len(comp), p), np.nan)
    frac_err = np.full((len(comp), p), np.nan)
    mfrac_err = np.full((len(comp), p), np.nan)
    replicates = (np.full((len(comp), jackknife_blocks, p), np.nan)
                  if jackknife_blocks >= 3 else None)
    mass_replicates = None if replicates is None else replicates.copy()
    covariance = None if replicates is not None else np.full((len(comp), p, p), np.nan)
    mass_covariance = None if covariance is None else covariance.copy()
    chi2 = np.full(len(comp), np.nan)
    n_used = np.zeros(len(comp), dtype=int)
    init = None
    for k in np.unique(comp.segment):
        idx = np.flatnonzero(comp.segment == k)
        pos = idx.astype(float) if by_count else seconds[idx]
        lo, hi = _window_bounds(pos, width if by_count else 60.0 * width, placement, by_count)
        for j, i in enumerate(idx):
            w = idx[lo[j]:hi[j]]
            w = w[ok[w]]
            n_used[i] = w.size
            if w.size < max(min_points, 3):
                continue
            Xw, Ew = X[w], E[w]
            Cw = None if C is None else C[w]
            zero = np.zeros(w.size, dtype=int)
            try:
                rho, cov, _, f = _split_fit(Xw, Ew, Cw, zero, "group", gases, r, init=init,
                                            errors=covariance is not None)
            except PlumeIRError:
                continue
            if f is not None:
                init = f.loadings
                chi2[i] = f.reduced_chi2
            fe = _propagate(rho, cov, gases, r)
            ratio[i], frac[i], mfrac[i] = fe["ratio"], fe["frac"], fe["mfrac"]
            if covariance is not None:
                err[i], frac_err[i], mfrac_err[i] = fe["ratio_err"], fe["frac_err"], fe["mfrac_err"]
                covariance[i], mass_covariance[i] = fe["frac_cov"], fe["mfrac_cov"]
            if jackknife_blocks >= 3 and w.size >= 2 * jackknife_blocks:
                blocks = np.arange(w.size) * jackknife_blocks // w.size
                reps = []
                for b in range(jackknife_blocks):
                    keep = blocks != b
                    try:
                        rep, *_ = _split_fit(Xw[keep], Ew[keep],
                                             None if Cw is None else Cw[keep], zero[keep],
                                             "group", gases, r,
                                             init=None if f is None else f.loadings,
                                             errors=False)
                    except PlumeIRError:
                        reps = []
                        break
                    reps.append(rep)
                if reps:
                    r_rep, f_rep, m_rep = _derive(np.array(reps), gases, r)
                    err[i], frac_err[i], mfrac_err[i] = (
                        _jackknife_err(r_rep), _jackknife_err(f_rep), _jackknife_err(m_rep))
                    replicates[i], mass_replicates[i] = f_rep, m_rep
    table = pd.DataFrame({"time": comp.time, "series": comp.series, "segment": comp.segment,
                          "n": n_used, "reduced_chi2": chi2})
    for j, gas in enumerate(gases):
        table[gas] = ratio[:, j]
        table[f"{gas}_err"] = err[:, j]
        table[f"{gas}_frac"] = frac[:, j]
        table[f"{gas}_frac_err"] = frac_err[:, j]
        table[f"{gas}_mfrac"] = mfrac[:, j]
        table[f"{gas}_mfrac_err"] = mfrac_err[:, j]
    return MovingComposition(gases=gases, reference=reference, width=float(width), unit=unit,
                             placement=placement, excess=excess, table=table,
                             replicates=replicates, mass_replicates=mass_replicates,
                             covariance=covariance, mass_covariance=mass_covariance)


def normalised_residuals(comp: CompositionTable, c: Composition, excess: bool = False) -> pd.DataFrame:
    """
    Residuals of a composition's rank-1 fit, in units of each value's error.

    Under the model they are unit-variance noise; a gas whose residuals are
    wider, or structured in time, carries what one source does not explain.
    Each gas is scaled by its own error only: where gases fitted in one
    window have correlated errors, their residuals are correlated too.

    Parameters
    ----------
    comp : CompositionTable
        The table ``c`` was computed from.
    c : Composition
    excess : bool
        As passed to :func:`composition`.

    Returns
    -------
    pandas.DataFrame
        One column per gas, one row per spectrum; NaN for spectra left out.
    """
    if c.fit is None:
        raise PlumeIRError("no gas fit: the composition has one gas")
    X, E = _matrix(comp, c.fit.gases, excess)
    f = c.fit
    R = (X - f.offsets - f.scores @ f.loadings.T) / E
    R[~f.used] = np.nan
    return pd.DataFrame(R, columns=f.gases)
