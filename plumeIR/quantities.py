"""
Every per-spectrum quantity of a series, by name.

One :class:`QuantityTable` holds what a series' results say about each
spectrum (every parameter of every window, fit quality, Xgas, the sun, the
path, the preprocessing), and turns a name into values.  Whatever lets the
user choose a quantity (the colour of a plot's points, an axis, a time
series) asks it, so a name means the same everywhere: **the retrieved
quantity**.  No Matplotlib.

Names, in any case::

    [WINDOW_]NAME[.err]

    SO2, plume_temp       a target: from the window that declares it
    FIT1_SO2, PATH_CH4    that window's value, target or not
    FIT2_R2, FIT2_rmse    fit quality
    XN2O, FIT1_XN2O       Xgas [ppm] (solar)
    dXN2O                 ΔX [ppm] (solar, once ``plumeIR analyse`` has run)
    sun_fraction, sun_elev, airmass, tracer_path, reg_lag_mid, ...
                          of the whole spectrum
    SO2.err               the 1σ error

and the words ``time``, ``plume`` (the SO2 column, else the first target's),
``tracer`` (layer: the path from the ``*PATH`` window; solar: XN2O, since the
N2O slant column itself mostly follows the sun's elevation) and ``visible``
(``sun_fraction``, its former name).

A name without a window is, in order: a whole-spectrum quantity; a target; the
only window's that has it; the only window's that *fits* it (held in the
others).  Otherwise it is ambiguous, an error that lists the qualified names.

Species are slant columns (molec cm⁻², aerosols g m⁻²); other parameters their
value.  A failed fit has no values, but keeps its R² and RMSE.
"""

from __future__ import annotations

import logging
from collections.abc import Iterable, Sequence
from dataclasses import dataclass, replace
from pathlib import Path

import numpy as np
import pandas as pd

from plumeIR.config.keys import PATH_SECTION
from plumeIR.config.objects import DUAL_ATM_SUFFIX, EmissionGeometry, SolarGeometry
from plumeIR.constants import LEGACY_AEROSOL_NAMES, LEGACY_PARAMETER_NAMES
from plumeIR.exceptions import ConfigError
from plumeIR.labels import COLUMN_UNITS, SERIES_LABELS, parameter_unit, pretty, with_unit
from plumeIR.retrieval.results import (
    COL_ERROR, COL_KIND, COL_PARAM, COL_R2, COL_RMSE, COL_SCD, COL_SCD_ERR, COL_SPECTRUM,
    COL_SUCCESS, COL_TARGET, COL_VALUE, COL_VARIED, COL_WINDOW, COL_XGAS, COL_XGAS_ERR,
    _species_of,
)

logger = logging.getLogger(__name__)

#: Names that are not quantities of a window or spectrum.
WORDS: tuple[str, ...] = ("time", "plume", "tracer")
#: The colour of a plot's points only: the y species' own colour.
SPECIES = "species"
ERROR_SUFFIX = ".err"
#: The well-mixed gas whose Xgas follows the light path (solar ``tracer``).
SOLAR_TRACER = "N2O"

#: Whole-spectrum quantities of a solar series.
SUN_NAMES: tuple[str, ...] = ("sun_fraction", "sun_fraction_mir", "sun_fraction_nir",
                              "sun_elev", "sun_az", "sun_sigma_elev", "airmass")
#: Prefixes of the preprocessing quantities (``preprocess.csv``), accepted
#: before a run has measured them.
_PREPROCESS_PREFIXES: tuple[str, ...] = ("bkg_", "reg_", "env_")
#: ``results_wide.csv`` columns under another name here.
_WIDE_NAMES: dict[str, str] = {"tracer_path_km": "tracer_path", "airmass_plane": "airmass"}

_COLUMN_KINDS: tuple[str, ...] = ("GAS_ATM", "GAS_PLUME", "AERO_PLUME")


class QuantityError(ConfigError):
    """A name that is not, or not unambiguously, a quantity of the series."""


class AmbiguousQuantityError(QuantityError):
    """
    A name that several windows have.

    Attributes
    ----------
    names : list of str
        The qualified names.
    """

    def __init__(self, message: str, names: list[str]) -> None:
        super().__init__(message)
        self.names = names


@dataclass(frozen=True)
class Quantity:
    """
    One per-spectrum quantity.

    Attributes
    ----------
    name : str
        Canonical name, e.g. ``'FIT3_atm_temp'``.
    values : np.ndarray
        One per spectrum asked for; NaN where missing.  ``datetime64`` for the
        times of a series whose spectra have them.
    errors : np.ndarray or None
        1σ, where the quantity has an error.
    label, unit : str
        For an axis or a colour bar (mathtext).
    window : str or None
    species : str or None
        Of a column (a dual gas's ambient part included); ``None`` for
        anything else.
    """
    name:   str
    values: np.ndarray
    errors: np.ndarray | None = None
    label:  str = ""
    unit:   str = ""
    window: str | None = None
    species: str | None = None

    @property
    def is_mass_column(self) -> bool:
        """A column in g m⁻² (an aerosol's)."""
        return self.species is not None and self.unit == COLUMN_UNITS[True]

    @property
    def axis_label(self) -> str:
        """``'label [unit]'``."""
        return with_unit(self.label, self.unit)

    @property
    def is_time(self) -> bool:
        return np.issubdtype(self.values.dtype, np.datetime64)

    @property
    def is_fraction(self) -> bool:
        """On a fixed 0-1 scale (the sun fraction), so that figures compare."""
        return self.name.startswith("sun_fraction") and not self.name.endswith(ERROR_SUFFIX)

    @property
    def has_values(self) -> bool:
        """Whether any spectrum has a value."""
        return self.is_time or bool(np.isfinite(self.values).any())


@dataclass(frozen=True)
class _Entry:
    """One parameter of one window."""
    window: str
    name:   str
    kind:   str           # ParameterKind name
    target: bool
    varied: bool

    @property
    def is_column(self) -> bool:
        return self.kind in _COLUMN_KINDS and not self.name.startswith(("r0_", "wt_"))


@dataclass(frozen=True)
class _Ref:
    """
    What a name refers to.

    ``field``: ``time``, ``species``, ``series``, ``value``, ``xgas``,
    ``dxgas``, ``r2`` or ``rmse``; ``key`` the parameter or series name;
    ``name`` the canonical name, without the error suffix.
    """
    field:  str
    name:   str
    key:    str = ""
    window: str | None = None
    error:  bool = False
    bare:   bool = False     # a target without its window: labelled without it


def split_pair(text: str) -> tuple[str, str]:
    """
    ``(y, x)`` of a pair ``'Y:X'``.

    Raises
    ------
    QuantityError
    """
    y, _, x = (part.strip() for part in text.partition(":"))
    if not (x and y) or ":" in x:
        raise QuantityError(f"{text!r} is not a pair Y:X, e.g. HCl:SO2")
    return y, x


def geometry_name(geometry) -> str | None:
    """``'layer'``, ``'emission'``, ``'solar'``, or ``None`` without a geometry."""
    if geometry is None:
        return None
    if isinstance(geometry, SolarGeometry):
        return "solar"
    return "emission" if isinstance(geometry, EmissionGeometry) else "layer"


def spectrum_times(ids: Sequence[str]) -> np.ndarray | None:
    """Acquisition times (``datetime64[ns]``) of spectra named by them, else ``None``."""
    t = pd.to_datetime(pd.Series(list(ids), dtype=object), errors="coerce", format="ISO8601")
    if len(t) and not t.isna().any():
        return t.to_numpy(dtype="datetime64[ns]")
    return None


class QuantityTable:
    """
    The per-spectrum quantities of one series, by name (module docstring).

    Built empty from a run's configuration (:meth:`for_windows`), which is
    enough to check a name, and filled as results arrive (:meth:`add`); or
    complete from a finished series (:meth:`from_table`,
    :meth:`from_results`).

    Parameters
    ----------
    geometry : str or None
        :func:`geometry_name`.
    pending : bool
        Results are still to come, so the names of whole-spectrum quantities
        not measured yet are accepted (with no values).
    """

    def __init__(self, geometry: str | None = None, pending: bool = False) -> None:
        self.geometry, self.pending = geometry, pending
        self._entries: dict[tuple[str, str], _Entry] = {}
        # (window, parameter) or window → {spectrum id: (value, error)}
        self._values: dict[tuple[str, str], dict] = {}
        self._xgas: dict[tuple[str, str], dict] = {}
        self._dxgas: dict[tuple[str, str], dict] = {}
        self._fit: dict[str, dict] = {}              # window → id → (r2, rmse)
        self._series: dict[str, dict[str, float]] = {}
        self._utc: dict[str, np.datetime64] = {}

    # ------------------------------------------------------------------
    # Construction
    # ------------------------------------------------------------------

    @classmethod
    def for_windows(cls, windows: dict, params: dict, geometry=None) -> "QuantityTable":
        """
        The names of a run about to start.

        Parameters
        ----------
        windows, params : dict
            ``FitWindowConfig`` and ``ParameterSet`` by window label.
        geometry : optional
            The run's geometry.
        """
        out = cls(geometry_name(geometry), pending=True)
        for label, w in windows.items():
            for p in params.get(label) or ():
                out._entries[label, p.name] = _Entry(
                    label, p.name, p.kind.name, _species_of(p.name) in w.targets, p.vary)
        return out

    @classmethod
    def from_table(cls, table, geometry=None) -> "QuantityTable":
        """The quantities of a ``ResultsTable``."""
        out = cls(geometry_name(geometry))
        out.add(table.df)
        return out

    @classmethod
    def from_results(cls, stored) -> "QuantityTable":
        """
        Everything a results folder holds (``plumeIR.output.load_results``):
        its long table, and where present the observation columns of
        ``results_wide.csv``, ``preprocess.csv`` and ``analysis/xgas.csv``.
        """
        from plumeIR.analysis.cli import ANALYSIS_DIR
        from plumeIR.analysis.xgas import COL_VISIBLE_LEGACY, XGAS_NAME
        from plumeIR.output import PREP_NAME, WIDE_NAME

        out = cls.from_table(stored.table, stored.config.get("geometry"))
        folder = Path(stored.results_dir)

        def read(path: Path) -> pd.DataFrame | None:
            if not path.is_file():
                return None
            try:
                return pd.read_csv(path, dtype={COL_SPECTRUM: str})
            except (OSError, ValueError) as exc:      # ValueError: every pandas parse error
                logger.warning("%s could not be read, its quantities are missing: %s", path, exc)
                return None

        wide = read(folder / WIDE_NAME)
        if wide is not None:
            for old, new in COL_VISIBLE_LEGACY.items():
                if old in wide and new not in wide:
                    wide = wide.rename(columns={old: new})
            out.add_observations(wide.set_index(COL_SPECTRUM))
        prep = read(folder / PREP_NAME)
        if prep is not None:
            out.add_preprocess(prep)
        xgas = read(folder / ANALYSIS_DIR / XGAS_NAME)
        if xgas is not None:
            out.add_xgas(xgas)
        return out

    def add(self, rows: pd.DataFrame) -> None:
        """
        Add rows of a long results table (every parameter of some spectra).
        """
        if rows.empty:
            return
        for (w, name), g in rows.groupby([COL_WINDOW, COL_PARAM], sort=False):
            key = (str(w), str(name))
            kind = str(g[COL_KIND].iloc[0])
            old = self._entries.get(key)
            varied = bool(g[COL_VARIED].any()) or (old is not None and old.varied)
            e = _Entry(*key, kind, bool(g[COL_TARGET].any()), varied)
            self._entries[key] = e
            ids = [str(s) for s in g[COL_SPECTRUM]]
            ok = g[COL_SUCCESS].to_numpy(bool)

            def pairs(value: str, error: str) -> dict:
                v = np.where(ok, g[value].to_numpy(float), np.nan)
                s = np.where(ok, g[error].to_numpy(float), np.nan)
                return dict(zip(ids, zip(v, s)))

            self._values.setdefault(key, {}).update(
                pairs(COL_SCD, COL_SCD_ERR) if e.is_column else pairs(COL_VALUE, COL_ERROR))
            if kind == "GAS_ATM" and COL_XGAS in g:
                self._xgas.setdefault(key, {}).update(pairs(COL_XGAS, COL_XGAS_ERR))
            self._fit.setdefault(key[0], {}).update(
                zip(ids, zip(g[COL_R2].astype(float), g[COL_RMSE].astype(float))))

    def add_observations(self, frame: pd.DataFrame) -> None:
        """
        Add the observation columns of the wide table (``output.observation_table``,
        or ``results_wide.csv``), indexed by spectrum id: sun, path and UTC.
        ``sun_fraction`` is the lower of the ranges measured.
        """
        for col in frame.columns:
            name = _WIDE_NAMES.get(col, col)
            if name == "tracer_path" or name in SUN_NAMES:
                self._set_series(name, frame.index, frame[col])
        if "time_utc" in frame:
            t = pd.to_datetime(frame["time_utc"], utc=True, errors="coerce", format="ISO8601")
            self._utc = dict(zip((str(i) for i in frame.index),
                                 t.dt.tz_convert(None).to_numpy("datetime64[ns]")))
        ranges = [c for c in ("sun_fraction_mir", "sun_fraction_nir") if c in frame]
        if ranges:
            self._set_series("sun_fraction", frame.index, frame[ranges].min(axis=1))

    def add_preprocess(self, frame: pd.DataFrame) -> None:
        """Add the numbers of ``preprocess.csv`` (a ``spectrum_id`` column)."""
        if COL_SPECTRUM not in frame:
            return
        for col in frame.columns:
            if col.startswith(_PREPROCESS_PREFIXES) and pd.api.types.is_numeric_dtype(frame[col]):
                self._set_series(col, frame[COL_SPECTRUM], frame[col])

    def add_xgas(self, frame: pd.DataFrame) -> None:
        """
        Add ΔX from the Xgas analysis (``XgasTable.to_frame``, ``xgas.csv``),
        replacing any from an earlier one.
        """
        self._dxgas = {}
        if frame.empty or "delta_ppm" not in frame:
            return
        for (w, gas), g in frame.groupby(["window", "gas"], sort=False):
            key = next((k for k in ((w, gas), (w, f"{gas}{DUAL_ATM_SUFFIX}"))
                        if k in self._entries and self._entries[k].kind == "GAS_ATM"), None)
            if key is not None:
                self._dxgas[key] = dict(zip(
                    (str(s) for s in g[COL_SPECTRUM]),
                    zip(g["delta_ppm"].astype(float), g["delta_ppm_error"].astype(float))))

    def _set_series(self, name: str, ids: Iterable, values: Iterable) -> None:
        """Values of a whole-spectrum quantity; one with no value at all is left out."""
        v = np.asarray(values, dtype=float)
        if np.isfinite(v).any():
            self._series[name] = dict(zip((str(i) for i in ids), v))

    # ------------------------------------------------------------------
    # Names
    # ------------------------------------------------------------------

    @property
    def windows(self) -> list[str]:
        return list(dict.fromkeys(w for w, _ in self._entries))

    @property
    def targets(self) -> list[str]:
        """Names of the targets, species first."""
        t = [e for e in self._entries.values() if e.target]
        return list(dict.fromkeys([e.name for e in t if e.is_column]
                                  + [e.name for e in t if not e.is_column]))

    @property
    def series_names(self) -> list[str]:
        """Whole-spectrum quantities held, or (pending) certain to come."""
        names = list(self._series)
        if self.pending:
            names += [n for n in (SUN_NAMES if self.geometry == "solar" else ())
                      if n not in names]
            if PATH_SECTION in self.windows and "tracer_path" not in names:
                names.append("tracer_path")
        return names

    def canonical(self, name: str) -> str:
        """
        ``name`` in its canonical spelling, without reading any value.

        Raises
        ------
        QuantityError
            If it is unknown or ambiguous.
        """
        ref = self._parse(name)
        return ref.name + (ERROR_SUFFIX if ref.error else "")

    def describe_names(self) -> str:
        """The names there are, for an error message."""
        first = list(dict.fromkeys([SPECIES, *WORDS, *self.targets, *self.series_names]))
        rest = list(dict.fromkeys(n for _, n in self._entries if n not in self.targets))
        text = ", ".join(first)
        if self.windows:
            text += (f"; or WINDOW_NAME, with WINDOW one of {', '.join(self.windows)} and NAME "
                     f"R2, rmse or a parameter ({', '.join([*self.targets, *rest])})")
        return text

    def _unknown(self, name: str) -> QuantityError:
        return QuantityError(f"{name!r} is not a quantity of this series; choose from "
                             f"{self.describe_names()}")

    def _in_window(self, window: str, name: str) -> _Ref | None:
        """What ``name`` (lower case, no error suffix) is in one window."""
        if name in ("r2", "rmse"):
            return _Ref(name, f"{window}_{'R2' if name == 'r2' else name}", window=window)
        here = {e.name.lower(): e for (w, _), e in self._entries.items() if w == window}
        legacy = {**LEGACY_PARAMETER_NAMES, **LEGACY_AEROSOL_NAMES}
        old = next((new for k, new in legacy.items() if k.lower() == name), None)
        e = here.get(name) or (here.get(old.lower()) if old else None)
        if e is not None:
            return _Ref("value", f"{window}_{e.name}", e.name, window)
        if self.geometry == "solar":
            for prefix, field, mark in (("dx", "dxgas", "dX"), ("x", "xgas", "X")):
                if not name.startswith(prefix):
                    continue
                gas = name[len(prefix):]
                # The ambient part of a dual gas carries its Xgas.
                for key in (gas, gas + DUAL_ATM_SUFFIX):
                    e = here.get(key)
                    if e is not None and e.kind == "GAS_ATM":
                        shown = mark + e.name.removesuffix(DUAL_ATM_SUFFIX)
                        return _Ref(field, f"{window}_{shown}", e.name, window)
        return None

    def _parse(self, name: str) -> _Ref:
        """What ``name`` refers to; :class:`QuantityError` if nothing or several things."""
        text = str(name).strip()
        low = text.lower()
        error = low.endswith(ERROR_SUFFIX)
        if error:
            low = low[: -len(ERROR_SUFFIX)]
            ref = self._parse(low)
            if ref.field not in ("value", "xgas", "dxgas"):
                raise QuantityError(f"{name!r}: {ref.name} has no error")
            return replace(ref, error=True)

        if low in ("time", SPECIES):
            return _Ref(low, low)
        if low == "plume":
            species = [e.name for e in self._entries.values() if e.target and e.is_column
                       and not e.name.endswith(DUAL_ATM_SUFFIX)]
            if not species:
                raise QuantityError("'plume': the series has no target species")
            low = ("SO2" if "SO2" in species else species[0]).lower()
        elif low == "visible":
            low = "sun_fraction"
        elif low == "tracer":
            if self.geometry == "solar":
                try:
                    return self._parse("X" + SOLAR_TRACER)
                except QuantityError as exc:
                    raise QuantityError(f"'tracer' is X{SOLAR_TRACER} in a solar series: "
                                        f"{exc}") from None
            if "tracer_path" not in self.series_names:
                raise QuantityError("'tracer': the series has no path tracer (a layer config's "
                                    "*PATH window)")
            low = "tracer_path"

        if low in SUN_NAMES and self.geometry not in ("solar", None):
            raise QuantityError(f"{name!r} needs a solar series")
        # Windows before anything else, longest label first (FIT1 before FIT).
        for w in sorted(self.windows, key=len, reverse=True):
            if low.startswith(w.lower() + "_"):
                ref = self._in_window(w, low[len(w) + 1:])
                if ref is None:
                    names = [n for v, n in self._entries if v == w]
                    raise QuantityError(f"{name!r}: {w} has no such parameter; it has "
                                        f"{', '.join(names)}, R2, rmse")
                return ref
        for s in self.series_names:
            if s.lower() == low:
                return _Ref("series", s, s)
        if self.pending and low.startswith(_PREPROCESS_PREFIXES):
            return _Ref("series", low, low)

        found = [r for w in self.windows if (r := self._in_window(w, low)) is not None]
        if not found:
            raise self._unknown(name)
        entries = [self._entries.get((r.window, r.key)) for r in found]
        target = [r for r, e in zip(found, entries) if e is not None and e.target]
        varied = [r for r, e in zip(found, entries) if e is not None and e.varied]
        for chosen in (target, found, varied):
            if len(chosen) == 1:
                ref = chosen[0]
                return replace(ref, name=ref.name[len(ref.window) + 1:], bare=chosen is target)
            if chosen is target and target:
                found = target           # a target in several windows: those, or none
                break
        names = [r.name for r in found]
        raise AmbiguousQuantityError(
            f"{name!r} is in several windows; say which: {', '.join(names)}", names)

    # ------------------------------------------------------------------
    # Values
    # ------------------------------------------------------------------

    def resolve(self, name: str, ids: Sequence) -> Quantity:
        """
        The quantity ``name`` for the spectra ``ids``.

        Parameters
        ----------
        name : str
        ids : sequence
            ``spectrum_id`` of the spectra wanted, in order.

        Returns
        -------
        Quantity

        Raises
        ------
        QuantityError
            If the name is unknown, ambiguous, or not a quantity
            (``'species'``).
        """
        ref = self._parse(name)
        ids = [str(i) for i in ids]
        if ref.field == SPECIES:
            raise QuantityError(f"{name!r} is a colour, not a quantity")
        if ref.field == "time":
            t = spectrum_times(ids)
            if t is not None:
                return Quantity("time", t, label="Time")
            return Quantity("time", np.arange(1.0, len(ids) + 1), label="Spectrum")
        if ref.field == "series":
            held = self._series.get(ref.key, {})
            label, unit = SERIES_LABELS.get(ref.key, (ref.key, ""))
            return Quantity(ref.name, np.array([held.get(i, np.nan) for i in ids], dtype=float),
                            label=label, unit=unit)
        if ref.field in ("r2", "rmse"):
            held = self._fit.get(ref.window, {})
            k = 0 if ref.field == "r2" else 1
            v = np.array([held.get(i, (np.nan, np.nan))[k] for i in ids], dtype=float)
            label = pretty("R2") if k == 0 else pretty("RMSE")
            return Quantity(ref.name, v, label=f"{label} ({ref.window})", window=ref.window)

        key = (ref.window, ref.key)
        store = {"value": self._values, "xgas": self._xgas, "dxgas": self._dxgas}[ref.field]
        held = store.get(key, {})
        nan = (np.nan, np.nan)
        pairs = np.array([held.get(i, nan) for i in ids], dtype=float).reshape(-1, 2)
        label, unit = self._label(ref)
        if ref.error:
            return Quantity(ref.name + ERROR_SUFFIX, pairs[:, 1], label=f"{label} error",
                            unit=unit, window=ref.window)
        e = self._entries[key]
        species = (e.name.removesuffix(DUAL_ATM_SUFFIX)
                   if ref.field == "value" and e.is_column else None)
        return Quantity(ref.name, pairs[:, 0], pairs[:, 1], label, unit, ref.window, species)

    def resolve_all(self, name: str, ids: Sequence) -> list[Quantity]:
        """
        As :meth:`resolve`, but a name that several windows have gives one
        quantity per window instead of an error.
        """
        try:
            return [self.resolve(name, ids)]
        except AmbiguousQuantityError as exc:
            error = ERROR_SUFFIX if name.strip().lower().endswith(ERROR_SUFFIX) else ""
            return [self.resolve(n + error, ids) for n in exc.names]

    def utc_times(self, ids: Sequence) -> np.ndarray | None:
        """UTC (``datetime64[ns]``) of the spectra, or ``None`` unless known for all."""
        t = np.array([self._utc.get(str(i), np.datetime64("NaT", "ns")) for i in ids],
                     dtype="datetime64[ns]")
        return t if len(t) and not np.isnat(t).any() else None

    def catalogue(self, ids: Sequence) -> list[Quantity]:
        """
        Every quantity with a value, under the shortest name that means it:
        each window's parameters, Xgas, ΔX and fit quality, then those of the
        whole spectrum.
        """
        out: list[Quantity] = []
        for w in self.windows:
            names = []
            for (v, p), e in self._entries.items():
                if v != w:
                    continue
                names.append(p)
                if self.geometry == "solar" and e.kind == "GAS_ATM":
                    names += [m + p.removesuffix(DUAL_ATM_SUFFIX) for m in ("X", "dX")]
            for n in (*names, "R2", "rmse"):
                q = self.resolve(f"{w}_{n}", ids)
                try:
                    short = self.resolve(n, ids)
                    q = short if short.window == w else q
                except QuantityError:
                    pass
                out.append(q)
        out += [self.resolve(s, ids) for s in self.series_names]
        return [q for q in out if q.has_values]

    def _label(self, ref: _Ref) -> tuple[str, str]:
        """``(label, unit)`` of a window's quantity; the window is named unless ``bare``."""
        e = self._entries[ref.window, ref.key]
        notes = []
        base = e.name.removesuffix(DUAL_ATM_SUFFIX)
        if ref.field == "value":
            text = pretty(base if e.kind in _COLUMN_KINDS else e.name)
            for prefix, sign in (("r0_", "$r_0$ "), ("wt_", "wt ")):
                if e.name.startswith(prefix):
                    text = sign + pretty(e.name[len(prefix):])
            if e.name.endswith(DUAL_ATM_SUFFIX) and e.kind == "GAS_ATM":
                notes.append("ambient")
            elif (ref.window, e.name + DUAL_ATM_SUFFIX) in self._entries:
                notes.append("plume")
            unit = COLUMN_UNITS[e.kind == "AERO_PLUME"] if e.is_column else parameter_unit(e.name)
        else:
            text, unit = ("ΔX" if ref.field == "dxgas" else "X") + pretty(base), "ppm"
        if not ref.bare:
            notes.append(ref.window)
        return text + (f" ({', '.join(notes)})" if notes else ""), unit

    def color_choices(self, ids: Sequence) -> list[str]:
        """
        The usual colours of a series' points that have values to show, for
        stepping through: time, the sun fraction, the tracer, the plume
        temperature, each target, and each window's R².
        """
        out: list[str] = []
        for name in ["time", "sun_fraction", "tracer", "plume_temp", *self.targets,
                     *(f"{w}_R2" for w in self.windows)]:
            try:
                q = self.resolve(name, ids)
            except QuantityError:
                continue
            if q.name in out or not q.has_values:
                continue
            if not q.is_time and np.ptp(q.values[np.isfinite(q.values)]) == 0:
                continue                     # held: one colour
            out.append(q.name)
        return out
