"""
Slant optical-depth tables for the solar geometry.

One :class:`SlantODTable` per ambient gas and fit window: the gas's optical
depth along the upward slant path to the sun, at the a priori profile, on a
grid of solar elevations.  The forward model queries it at each spectrum's
true (ephemeris) elevation and scales it by the gas's profile scaling.

**Build** (``slant_path='ray_traced'``): one RFMwrapper run per gas,
``RFM(type='zenith', path='ray')`` (rfmwrapper >= 0.7.0): an upward ray from
the observer traced through spherical shells with refraction (RFM limb mode),
every node in one driver, ``clc=False``.  RFM takes **apparent** elevations;
``getRayGeometry()`` returns each node's **true** elevation (the ray's
direction beyond the atmosphere, from RFM's own refractivity) and its slant
column.  The table is indexed by ``x = 1/sin(el_true)``, in which the optical
depth is close to linear; between nodes it is interpolated quadratically over
the three nearest nodes, the scheme :class:`AtmLayerLUT` uses over
``H2O_sc``.  For a continuum gas a second run at profile scaling 2 gives the
self-continuum part ``B = (OD(2) − 2·OD(1))/2`` per node, so the forward can
apply ``OD(s) = s·OD + (s² − s)·B`` (exact for a self-continuum that goes as the column squared).

The 90° node is the vertical path **from the same RFM mode**, so the vertical
column is the density integral of the profile; RFM's plane zenith mode
integrates pressure at constant gravity and dry air and is 0.1-0.7% low.

**``slant_path='plane_parallel'``** is the same class built from the 90° ray
alone: ``OD(x) = x·OD(90°)``, ``B(x) = x·B(90°)``, slant column ``x·VCD``,
apparent elevation equal to true.  One code path in the forward model; a
comparison against ``ray_traced`` isolates the geometry.

Measured with rfmwrapper 0.7.0 (2026-11-24, ``mls``, observer 0.1 km):
``clc=False`` costs <= 1.0e-4 relative OD against ``clc=True``, for 4-5x less
run time.
"""

from __future__ import annotations

import hashlib
import logging
import pickle
import tempfile
from dataclasses import dataclass, replace
from pathlib import Path

import numpy as np

from plumeIR.exceptions import ReferenceComputationError

logger = logging.getLogger(__name__)

SLANT_PATHS: tuple[str, ...] = ("ray_traced", "plane_parallel")

#: Number of elevation nodes, spaced uniformly in ``x = 1/sin(el)``.
#: Measured 2026-11-30 (``sas.atm`` and ``tro.atm``, min_elev 10°, worst midpoint between nodes against direct RFM
#: runs): column error 8 / 12 / 16 / 24 nodes, well-mixed gases ≤ 0.016 /
#: 0.0046 / 0.0019 / 0.00054 %, O3 0.038 / 0.011 / 0.0047 / 0.0013 %.
DEFAULT_NODE_COUNT: int = 16

#: Margin [deg] below ``min_elev`` for the lowest apparent node, so the table
#: covers ``min_elev`` in **true** elevation (bending is 0.085° at 10°).
NODE_MARGIN_DEG: float = 0.5

#: Bumped when the pickled layout or the file naming changes.
#:   2  window encoded in the file name, sliceable (2026-11-30)
_SCHEMA_VERSION: int = 2


def node_elevations(min_elev: float, n_nodes: int = DEFAULT_NODE_COUNT) -> np.ndarray:
    """
    Apparent elevations of the table nodes [deg], descending from 90°.

    Uniform in ``x = 1/sin(el)`` from 1 to ``1/sin(min_elev − margin)``.

    Parameters
    ----------
    min_elev : float
        Lowest true elevation the table must cover [deg].
    n_nodes : int
        Number of nodes (>= 3).

    Returns
    -------
    np.ndarray
        Shape ``(n_nodes,)``, first node exactly 90.0.
    """
    lowest = min_elev - NODE_MARGIN_DEG
    if lowest <= 0.0:
        raise ValueError(f"min_elev {min_elev} deg leaves no room for the node "
                         f"margin ({NODE_MARGIN_DEG} deg)")
    if n_nodes < 3:
        raise ValueError("a slant table needs at least 3 nodes")
    x = np.linspace(1.0, 1.0 / np.sin(np.radians(lowest)), n_nodes)
    el = np.degrees(np.arcsin(1.0 / x))
    el[0] = 90.0
    return el


@dataclass(frozen=True)
class SlantQuery:
    """
    A slant table at one true elevation.

    Attributes
    ----------
    od : np.ndarray
        Slant optical depth at the a priori profile, shape ``(n_wn,)``.
    cont : np.ndarray or None
        Self-continuum part of ``od`` (continuum gases), else None.
    scd_prior : float
        A priori slant column [molec cm⁻²].
    vcd_prior : float
        A priori vertical column [molec cm⁻²].
    elev_apparent : float
        Apparent elevation of the ray [deg].
    """
    od:            np.ndarray
    cont:          np.ndarray | None
    scd_prior:     float
    vcd_prior:     float
    elev_apparent: float

    @property
    def airmass(self) -> float:
        """Effective airmass of the gas, ``scd_prior / vcd_prior``."""
        return self.scd_prior / self.vcd_prior


@dataclass(frozen=True)
class SlantODTable:
    """
    Slant optical depth of one gas against solar elevation.

    Attributes
    ----------
    gas : str
    slant_path : str
        ``'ray_traced'`` or ``'plane_parallel'``.
    wn : np.ndarray
        Model wavenumber grid [cm⁻¹], shape ``(n_wn,)``.
    x : np.ndarray
        ``1/sin(el_true)`` of the nodes, ascending, shape ``(n_nodes,)``.
    el_true, el_apparent : np.ndarray
        True and apparent elevations of the nodes [deg].
    od : np.ndarray
        Slant optical depth at the a priori profile, ``(n_nodes, n_wn)``.
    cont : np.ndarray or None
        Self-continuum part ``B``, ``(n_nodes, n_wn)``; None for a gas whose
        column is scaled linearly.
    scd_prior : np.ndarray
        A priori slant column per node [molec cm⁻²].
    vcd_prior : float
        A priori vertical column [molec cm⁻²] (the 90° node).
    h_obs : float
        Observer altitude [km].
    """
    gas:         str
    slant_path:  str
    wn:          np.ndarray
    x:           np.ndarray
    el_true:     np.ndarray
    el_apparent: np.ndarray
    od:          np.ndarray
    cont:        np.ndarray | None
    scd_prior:   np.ndarray
    vcd_prior:   float
    h_obs:       float

    # ------------------------------------------------------------------
    # Query
    # ------------------------------------------------------------------

    def _weights(self, elev_true: float) -> tuple[np.ndarray, np.ndarray]:
        """Indices and Lagrange weights of the three nodes around ``elev_true``."""
        if not 0.0 < elev_true <= 90.0 + 1e-9:
            raise ValueError(f"{self.gas} slant table: elevation {elev_true} deg "
                             f"outside (0, 90]")
        xq = 1.0 / np.sin(np.radians(min(elev_true, 90.0)))
        tol = 1e-9 * (self.x[-1] - self.x[0])
        if xq < self.x[0] - tol or xq > self.x[-1] + tol:
            raise ValueError(
                f"{self.gas} slant table: true elevation {elev_true:.3f} deg is "
                f"outside the table ({self.el_true[-1]:.3f}-{self.el_true[0]:.3f} "
                f"deg); queries are never extrapolated. Lower min_elev to extend it")
        i = int(np.clip(np.searchsorted(self.x, xq) - 1, 0, self.x.size - 2))
        # three nodes: the bracket plus the neighbour nearer to the query
        if i == 0:
            idx = np.array([0, 1, 2])
        elif i == self.x.size - 2:
            idx = np.array([i - 1, i, i + 1])
        else:
            nearer_low = (xq - self.x[i]) < (self.x[i + 1] - xq)
            idx = np.array([i - 1, i, i + 1]) if nearer_low else np.array([i, i + 1, i + 2])
        xn = self.x[idx]
        w = np.array([
            (xq - xn[1]) * (xq - xn[2]) / ((xn[0] - xn[1]) * (xn[0] - xn[2])),
            (xq - xn[0]) * (xq - xn[2]) / ((xn[1] - xn[0]) * (xn[1] - xn[2])),
            (xq - xn[0]) * (xq - xn[1]) / ((xn[2] - xn[0]) * (xn[2] - xn[1])),
        ])
        return idx, w

    def query(self, elev_true: float) -> SlantQuery:
        """
        The table at a true elevation.

        Parameters
        ----------
        elev_true : float
            True solar elevation [deg], e.g. from :mod:`plumeIR.ephemeris`.

        Returns
        -------
        SlantQuery

        Raises
        ------
        ValueError
            Outside the table's elevation range (never extrapolated).
        """
        idx, w = self._weights(elev_true)
        od = w @ self.od[idx]
        cont = None if self.cont is None else w @ self.cont[idx]
        return SlantQuery(od=od, cont=cont,
                          scd_prior=float(w @ self.scd_prior[idx]),
                          vcd_prior=float(self.vcd_prior),
                          # interpolate the bending, which is smooth in x; the
                          # elevation itself is not (asin(1/x) near the zenith)
                          elev_apparent=float(elev_true + w @ (self.el_apparent[idx]
                                                               - self.el_true[idx])))

    # ------------------------------------------------------------------
    # Build
    # ------------------------------------------------------------------

    @classmethod
    def compute(
        cls,
        gas: str,
        atm_path: Path,
        h_obs: float,
        wn_start: float,
        wn_stop: float,
        nperwn: float,
        nodes: np.ndarray,
        continuum: bool = False,
        slant_path: str = "ray_traced",
    ) -> "SlantODTable":
        """
        Build a table with RFM (through rfmwrapper's upward ray).

        Parameters
        ----------
        gas : str
        atm_path : Path
            RFM atmosphere profile.
        h_obs : float
            Observer altitude [km].
        wn_start, wn_stop, nperwn : float
            Model grid.
        nodes : np.ndarray
            Apparent elevations [deg] (:func:`node_elevations`); must include
            90°.  ``plane_parallel`` uses the 90° row of the same run, scaled
            to the other nodes' ``x``.
        continuum : bool
            Also build the self-continuum part (second run at scaling 2).
        slant_path : str
            ``'ray_traced'`` or ``'plane_parallel'``.

        Returns
        -------
        SlantODTable

        Raises
        ------
        ReferenceComputationError
            If RFM refuses the observer (on the profile's base level) or a run
            fails.
        """
        if slant_path not in SLANT_PATHS:
            raise ValueError(f"slant_path {slant_path!r} not in {SLANT_PATHS}")
        nodes = np.sort(np.asarray(nodes, dtype=float))          # ascending
        if not np.isclose(nodes[-1], 90.0):
            raise ValueError("slant table nodes must include 90 deg (the vertical)")
        # Both paths come from the same run over every node, so a plane table
        # shares the ray table's vertical exactly: with several elevations in
        # one driver RFM computes only the first explicitly and scales the
        # others (<= 1e-4 relative OD, rfmwrapper decision 7.6), so a separate
        # 90°-only run would differ from the ray table's 90° node by ~1e-5.
        wn, od, el_true, scd = _ray_run(gas, atm_path, h_obs, wn_start, wn_stop,
                                        nperwn, nodes, scaling=1.0)
        cont = None
        if continuum:
            _, od2, _, _ = _ray_run(gas, atm_path, h_obs, wn_start, wn_stop,
                                    nperwn, nodes, scaling=2.0)
            cont = 0.5 * (od2 - 2.0 * od)

        if slant_path == "plane_parallel":
            v = int(np.argmax(nodes))                           # the 90° node
            el_true = nodes.copy()
            x = 1.0 / np.sin(np.radians(el_true))
            od = x[:, None] * od[v]
            cont = None if cont is None else x[:, None] * cont[v]
            scd = x * scd[v]
            el_app = el_true.copy()
        else:
            el_app = nodes.copy()
            x = 1.0 / np.sin(np.radians(el_true))

        order = np.argsort(x)                                    # x ascending: 90° first
        return cls(gas=gas, slant_path=slant_path, wn=wn, x=x[order],
                   el_true=el_true[order], el_apparent=el_app[order],
                   od=od[order], cont=None if cont is None else cont[order],
                   scd_prior=scd[order], vcd_prior=float(scd[order][0]),
                   h_obs=float(h_obs))

    def slice_window(self, wn_start: float, wn_stop: float) -> "SlantODTable":
        """
        This table restricted to a sub-window, by **exact slicing**.

        A table built over a wider range holds the narrower one's grid points:
        RFM evaluates the same monochromatic function on a commensurate grid
        (as for :meth:`GasLUT.slice_window`).  Measured against direct builds
        of the narrower window: identical (CH4 in a 2720-2800 cm⁻¹ window cut
        from 2690-2830), or within ~1e-7 relative, RFM's single-precision
        output (CH4, 2702-2706 from 2700-2710).  The slant and vertical columns
        do not depend on the window and are kept.

        Raises
        ------
        ValueError
            If the table does not cover the range or the bounds do not land
            on its grid (never interpolated).
        """
        wn = np.asarray(self.wn, dtype=float)
        step = float(np.median(np.diff(wn)))
        tol = 0.1 * step
        mask = (wn >= wn_start - tol) & (wn <= wn_stop + tol)
        if not mask.any():
            raise ValueError(f"slant table {self.gas} covers {wn[0]:.4f}-{wn[-1]:.4f} "
                             f"cm-1; no points in {wn_start:.4f}-{wn_stop:.4f}")
        sub = wn[mask]
        if abs(sub[0] - wn_start) > tol or abs(sub[-1] - wn_stop) > tol:
            raise ValueError(
                f"slant table {self.gas}: {wn_start:.4f}-{wn_stop:.4f} cm-1 does not "
                f"land on the cached grid ({sub[0]:.4f}-{sub[-1]:.4f}, step "
                f"{step:.6f}); refusing to interpolate")
        idx = np.flatnonzero(mask)
        return replace(self, wn=wn[idx], od=self.od[:, idx],
                       cont=None if self.cont is None else self.cont[:, idx])

    @classmethod
    def load_or_compute(cls, cache_dir: Path, recompute: bool = False,
                        **kwargs) -> "SlantODTable":
        """
        :meth:`compute`, cached on disk.

        The file name holds a hash of every input but the window (the
        profile's contents, the observer, ``nperwn``, the nodes, the continuum
        flag, the slant path, the rfmwrapper version) and the window itself,
        so a narrower window is cut from a wider cached build
        (:meth:`slice_window`) without rerunning RFM, as for ``GasLUT``.  The
        narrowest covering build is preferred.
        """
        import rfmwrapper

        from plumeIR.reference.gas_lut import _decode_name, _encode_wn

        gas = kwargs["gas"]
        wn_start, wn_stop = float(kwargs["wn_start"]), float(kwargs["wn_stop"])
        h = hashlib.sha256()
        h.update(f"slant-schema{_SCHEMA_VERSION}|rfmwrapper{rfmwrapper.__version__}".encode())
        h.update(Path(kwargs["atm_path"]).read_bytes())
        h.update(repr((gas, float(kwargs["h_obs"]), float(kwargs["nperwn"]),
                       bool(kwargs.get("continuum", False)),
                       kwargs.get("slant_path", "ray_traced"))).encode())
        h.update(np.asarray(kwargs["nodes"], dtype=float).tobytes())
        stem = f"slant_{gas}_{h.hexdigest()[:16]}"
        cache_dir = Path(cache_dir)
        path = cache_dir / f"{stem}_{_encode_wn(wn_start)}_{_encode_wn(wn_stop)}.pkl"

        if not recompute:
            if path.exists():
                logger.info("Loading cached slant table '%s'", path.name)
                return _load(path)
            tol = 0.5 / float(kwargs["nperwn"])
            covers = []
            for cand in cache_dir.glob(f"{stem}_*.pkl"):
                rng = _decode_name(cand)
                if rng is not None and rng[0] <= wn_start + tol and rng[1] >= wn_stop - tol:
                    covers.append((rng[1] - rng[0], cand))
            for _, cand in sorted(covers):
                try:
                    table = _load(cand).slice_window(wn_start, wn_stop)
                except ValueError as exc:
                    logger.debug("Cannot slice '%s': %s", cand.name, exc)
                    continue
                logger.info("Sliced cached slant table %s %.2f-%.2f cm-1 from '%s'",
                            gas, wn_start, wn_stop, cand.name)
                return table

        table = cls.compute(**kwargs)
        with path.open("wb") as fh:
            pickle.dump(table, fh, protocol=pickle.HIGHEST_PROTOCOL)
        logger.info("Slant table %s (%s): %d nodes, %.2f-90 deg, VCD %.4g",
                    table.gas, table.slant_path, table.x.size, table.el_true[-1],
                    table.vcd_prior)
        return table


def _load(path: Path) -> SlantODTable:
    """Unpickle a cached slant table."""
    with Path(path).open("rb") as fh:
        return pickle.load(fh)


def _ray_run(gas: str, atm_path: Path, h_obs: float, wn_start: float,
             wn_stop: float, nperwn: float, nodes: np.ndarray,
             scaling: float) -> tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
    """
    One rfmwrapper upward-ray run of one gas at apparent elevations ``nodes``.

    Returns
    -------
    tuple
        ``(wn, od, el_true, scd)``: grid, OD ``(n_nodes, n_wn)``, true
        elevations and slant columns [molec cm⁻²], in the order of ``nodes``
        (ascending).
    """
    from rfmwrapper import RFM, adjustAtm, readAtm, writeAtm

    # RFM reads gas names in any case, but rfmwrapper 0.7.0 looks each
    # requested gas up in the profile case-sensitively while readAtm
    # upper-cases the profile's names, so a mixed-case gas (HCl) fails as
    # "not found in the reference atmosphere".  Pass RFM the upper-case name.
    rfm_gas = gas.upper()
    tmp: Path | None = None
    path = Path(atm_path)
    if scaling != 1.0:
        atm = readAtm(str(atm_path))
        key = next((k for k in atm if str(k).upper() == rfm_gas), None)
        if key is None:
            raise ReferenceComputationError(
                f"Slant table for {gas}: the profile {Path(atm_path).name} has "
                f"no {gas}")
        atm = adjustAtm(atm, key, float(np.ravel(atm[key])[0]) * scaling)
        # rfmwrapper 0.7.0: readAtm keeps the "N ! No.Levels" record of a file
        # that writeAtm wrote in its header, and writeAtm adds its own, so a
        # profile written by rfmwrapper and rewritten here would carry it
        # twice and RFM stops (F-NXTPRF).  Keep the comment lines only.
        if "header" in atm:
            atm["header"] = np.array([h for h in np.ravel(atm["header"])
                                      if str(h).lstrip().startswith("!")])
        with tempfile.NamedTemporaryFile(suffix=".atm", delete=False) as tf:
            tmp = Path(tf.name)
        writeAtm(atm, str(tmp))
        path = tmp
    try:
        model = RFM(type="zenith", path="ray", wn_start=wn_start, wn_stop=wn_stop,
                    nperwn=nperwn, gas=rfm_gas, elev=[float(e) for e in nodes],
                    h_obs=float(h_obs), atm_path=str(path), out="OPT", silent=True)
        model.run()
        opt = model.getSpectra("opt")
        geo = model.getRayGeometry()
    except ValueError as exc:
        raise ReferenceComputationError(
            f"Slant table for {gas}: rfmwrapper refused the upward ray from "
            f"obs_height {h_obs} km: {exc}") from exc
    except (RuntimeError, KeyError) as exc:
        raise ReferenceComputationError(
            f"Slant table for {gas}: RFM run failed ({exc}); see rfm.log in "
            f"the run directory") from exc
    finally:
        if tmp is not None:
            tmp.unlink(missing_ok=True)

    if not np.allclose(np.asarray(opt.labels, dtype=float), nodes, atol=1e-3):
        raise ReferenceComputationError(
            f"Slant table for {gas}: RFM returned elevations {opt.labels}, "
            f"expected {nodes}")
    amounts = geo.amounts
    col = next((c for c in amounts.columns if str(c).upper() == gas.upper()), None)
    if col is None:
        raise ReferenceComputationError(
            f"Slant table for {gas}: no slant column for {gas} in the ray "
            f"geometry ({list(amounts.columns)})")
    return (np.asarray(opt.wn, dtype=float), np.asarray(opt.data, dtype=float),
            np.asarray(geo.elev_true, dtype=float),
            np.asarray(amounts[col], dtype=float))
