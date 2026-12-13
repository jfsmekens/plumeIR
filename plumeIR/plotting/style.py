"""
The plumeIR plot style: rcParams, colours, colour maps, figures and saving.

One dict, :data:`STYLE`, applied with :func:`style_context`
(``matplotlib.rc_context``) around figure creation and drawing;
:func:`apply_style` sets it globally, for scripts.  A plot function given no
axes makes its figure with :func:`new_figure` (a
``matplotlib.figure.Figure``, no pyplot), and :func:`save_figure` saves one.

Colour maps are named in :data:`plumeIR.constants.PLOT_CMAPS` and resolved
here (:func:`resolve_cmap`, :func:`gas_cmap`): ``cmc.`` names are cmcrameri,
any other is Matplotlib's, and a name that does not resolve logs a warning
and falls back to a map shipped with Matplotlib, never to another cmcrameri
one.

Imports numpy, matplotlib and :mod:`plumeIR.constants` only (no pyplot):
every plotting module imports it, so it must import none of them.  Was
``plumeIR/_style.py`` until 2026-12-10.

Ported from mieEODG/mieEODG/plotting.py with minor adaptations.
Original: mieEODG/mieEODG/plotting.py::_add_top_axis, lines 98–151.
"""

from __future__ import annotations

import logging
from contextlib import AbstractContextManager
from pathlib import Path

import numpy as np
import matplotlib as mpl
from matplotlib import colormaps
from matplotlib import colors as mcolors
from matplotlib.axes import Axes
from matplotlib.colors import Colormap
from matplotlib.figure import Figure

from plumeIR.constants import PLOT_CMAPS

logger = logging.getLogger(__name__)

# ---------------------------------------------------------------------------
# rcParams — consistent figure style across all plumeIR plots
# Ported from mieEODG/mieEODG/plotting.py, lines 40–57; extended 2026-11-10
# to the house style (ticks on four sides, legend size, Dark2 cycle).
# ---------------------------------------------------------------------------

STYLE: dict[str, object] = {
    "font.size":                     11,
    "axes.labelsize":                9,
    "axes.titlesize":                12,
    "figure.titlesize":              12,
    "legend.fontsize":               8,
    "legend.title_fontsize":         8,
    "xtick.labelsize":               9,
    "xtick.direction":               "in",
    "xtick.top":                     True,
    "ytick.labelsize":               9,
    "ytick.direction":               "in",
    "ytick.right":                   True,
    "lines.linewidth":               0.9,
    "axes.grid":                     True,
    "grid.linewidth":                0.5,
    "grid.alpha":                    0.5,
    "grid.linestyle":                "--",
    "axes.axisbelow":                True,
    "axes.prop_cycle":               mpl.cycler(color=mpl.colormaps["Dark2"].colors),
    "figure.constrained_layout.use": True,
    "axes.formatter.limits":         (-4, 4),
    "errorbar.capsize":              2,
    "savefig.dpi":                   150,
    "savefig.bbox":                  "tight",
}

#: Font size for annotations (house style).
ANNOTATION_SIZE = 7


def style_context() -> AbstractContextManager:
    """
    Context manager applying :data:`STYLE` (``matplotlib.rc_context``).

    Wrap figure creation and every redraw in it; global rcParams are left
    untouched.
    """
    return mpl.rc_context(STYLE)


def apply_style() -> None:
    """
    Apply the plumeIR matplotlib style globally.

    For scripts; library and client code use :func:`style_context` instead.
    Safe to call multiple times.
    """
    mpl.rcParams.update(STYLE)


# ---------------------------------------------------------------------------
# Colours
# ---------------------------------------------------------------------------

#: Markers paired with the discrete colours, so a series is identifiable
#: without colour (greyscale print, colour-vision deficiency).
MARKERS: tuple[str, ...] = ("o", "s", "^", "D", "v", "P", "X", "*")
LINESTYLES: tuple[str, ...] = ("-", "--", "-.", ":")


def discrete_colors(n: int) -> list[tuple[float, float, float]]:
    """
    ``n`` colours for discrete series: Dark2 (8), then tab20 beyond 8.

    Parameters
    ----------
    n : int
        Number of series.

    Returns
    -------
    list of RGB tuples
    """
    cmap = mpl.colormaps["Dark2"] if n <= 8 else mpl.colormaps["tab20"]
    base = list(cmap.colors)
    return [base[i % len(base)] for i in range(n)]


def lighten(color, amount: float = 0.6) -> tuple[float, float, float]:
    """
    A lighter version of ``color``, for background or reference data.

    Parameters
    ----------
    color
        Any Matplotlib colour.
    amount : float
        0 returns the colour, 1 returns white.

    Returns
    -------
    tuple of float
        RGB.
    """
    rgb = np.asarray(mcolors.to_rgb(color))
    return tuple(float(v) for v in rgb + (1.0 - rgb) * amount)


# ---------------------------------------------------------------------------
# Wavelength tick candidates
# Ported from mieEODG/mieEODG/plotting.py, lines 63–75
# ---------------------------------------------------------------------------

_WL_TICKS_UM: list[float] = [
    0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0,
    1.25, 1.5, 2.0, 2.5,
    3, 4, 5, 6, 7, 8, 9, 10, 12, 15, 20,
    25, 30, 50, 75, 100, 150, 200,
]
_WL_TICKS_NM: list[float] = [
    400, 450, 500, 550, 600, 650, 700,
    750, 800, 900, 1000, 1200,
    1500, 2000, 2500, 3000, 5000,
]
_WL_TICKS_MAX: int = 12


# ---------------------------------------------------------------------------
# Conversion helpers (self-inverse for secondary_xaxis)
# Ported from mieEODG/mieEODG/plotting.py, lines 82–91
# ---------------------------------------------------------------------------

def _fw(x):
    """Wavenumber (cm⁻¹) ↔ wavelength (µm).  Self-inverse."""
    with np.errstate(divide="ignore", invalid="ignore"):
        return np.where(np.asarray(x) != 0, 1.0e4 / np.asarray(x), np.nan)


def _fn(x):
    """Wavenumber (cm⁻¹) ↔ wavelength (nm).  Self-inverse."""
    with np.errstate(divide="ignore", invalid="ignore"):
        return np.where(np.asarray(x) != 0, 1.0e7 / np.asarray(x), np.nan)


# ---------------------------------------------------------------------------
# Secondary top-axis
# Ported from mieEODG/mieEODG/plotting.py::_add_top_axis, lines 98–151
# (named add_top_axis here since 2026-12-10)
# ---------------------------------------------------------------------------

def add_top_axis(
    ax: Axes,
    units: str = "um",
) -> Axes | None:
    """
    Attach a secondary x-axis on top showing wavelength.

    The primary axis is assumed to show wavenumber [cm⁻¹].  Tick
    positions are chosen from a pre-defined candidate list and thinned
    if too many would be shown.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
        Primary (wavenumber) axes.
    units : {'um', 'nm'}
        Units for the secondary axis.  Default ``'um'`` (µm).

    Returns
    -------
    matplotlib.axes.Axes or None
        The secondary axes, or ``None`` if primary limits are not
        strictly positive.
    """
    lo, hi = ax.get_xlim()
    wn_lo, wn_hi = min(lo, hi), max(lo, hi)
    if not (wn_lo > 0 and wn_hi > 0):
        return None

    if units == "nm":
        conv        = _fn
        ticks_cand  = _WL_TICKS_NM
        xlabel      = "Wavelength [nm]"
    else:
        conv        = _fw
        ticks_cand  = _WL_TICKS_UM
        xlabel      = "Wavelength [µm]"

    secax = ax.secondary_xaxis("top", functions=(conv, conv))

    wl_lo, wl_hi = sorted([conv(wn_lo), conv(wn_hi)])
    visible = [t for t in ticks_cand if wl_lo <= t <= wl_hi]
    if len(visible) > _WL_TICKS_MAX:
        step    = (len(visible) + _WL_TICKS_MAX - 1) // _WL_TICKS_MAX
        visible = visible[::step]
    if visible:
        secax.xaxis.set_ticks(visible)

    secax.set_xlabel(xlabel, fontsize=9)
    return secax


# ---------------------------------------------------------------------------
# Figures and saving
# ---------------------------------------------------------------------------

#: House figure sizes [in]: a spectrum, a single panel, one panel in a grid.
SPECTRUM_SIZE: tuple[float, float] = (10.0, 4.2)
PANEL_SIZE: tuple[float, float] = (6.4, 4.4)
GRID_PANEL_SIZE: tuple[float, float] = (3.0, 2.7)

#: Resolution of saved figures [dpi].
SAVE_DPI = 150


def new_figure(figsize: tuple[float, float] = PANEL_SIZE, **kwargs) -> Figure:
    """
    A figure for a plot function given no axes: a
    ``matplotlib.figure.Figure`` with constrained layout, not registered with
    pyplot (so nothing opens a window, and nothing needs closing).

    Call it inside :func:`style_context`, so the figure takes the style.

    Parameters
    ----------
    figsize : tuple of float
        Width and height [in].
    **kwargs
        Passed to ``Figure``.
    """
    kwargs.setdefault("layout", "constrained")
    return Figure(figsize=figsize, **kwargs)


def axes_or_new(ax: "Axes | None", figsize: tuple[float, float] = PANEL_SIZE
                ) -> tuple[Figure, "Axes"]:
    """
    ``(ax.figure, ax)``, or a new figure (:func:`new_figure`) with one axes.

    The start of every plot function given ``ax=None``; call it inside
    :func:`style_context`.
    """
    if ax is None:
        ax = new_figure(figsize).add_subplot()
    return ax.figure, ax


def save_figure(fig: Figure, path: str | Path, dpi: int = SAVE_DPI) -> Path:
    """
    Save a figure (``bbox_inches='tight'``); the folder is created if missing.

    Parameters
    ----------
    fig : matplotlib.figure.Figure
    path : str or Path
        The format follows the suffix.
    dpi : int

    Returns
    -------
    Path
    """
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(path, dpi=dpi, bbox_inches="tight")
    return path


# ---------------------------------------------------------------------------
# Colour maps
# ---------------------------------------------------------------------------

#: For a species without a map of its own.
FALLBACK_CMAP_NAME = "cmc.grayC_r"
#: When a name does not resolve (Matplotlib's own, so always present).
_SAFE_CMAP_NAME = "Greys"


def resolve_cmap(name: str) -> Colormap:
    """
    The colour map of a name.

    Parameters
    ----------
    name : str
        ``"cmc.<map>"`` for cmcrameri, else a Matplotlib colour map name.

    Returns
    -------
    matplotlib.colors.Colormap
        Matplotlib's ``Greys`` for a name that does not resolve (logged).
    """
    try:
        if name.startswith("cmc."):
            import cmcrameri.cm as cmc

            return getattr(cmc, name[4:])
        return colormaps[name]
    except (ImportError, AttributeError, KeyError):
        logger.warning("Colour map %r not available; using %s", name, _SAFE_CMAP_NAME)
        return colormaps[_SAFE_CMAP_NAME]


def gas_cmap(species: str) -> Colormap:
    """Per-species colour map (:data:`plumeIR.constants.PLOT_CMAPS`), with a
    neutral fallback for a species without one."""
    return resolve_cmap(PLOT_CMAPS.get(species, FALLBACK_CMAP_NAME))
