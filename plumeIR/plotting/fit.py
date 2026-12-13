"""
One window's fit of one spectrum: measured and model spectra, the gas-free
background (or clear sky), the residual beneath.

    fig, (ax, ax_res) = plot_fit(fit)                    # a new figure
    fig, (ax, ax_res) = plot_fit(fit, axes=(ax, ax_res)) # into mine

``fit`` is a :class:`~plumeIR.retrieval.results.FitResult` (a run in
progress) or a :class:`~plumeIR.series.fits.StoredFit` (a results folder
reopened); both carry ``wn``, ``measured``, ``model``, ``continuum``,
``residual``, ``r2`` and ``success``.  :class:`FitPlot` is the same drawing
held for retuning: a layout creates it once and calls :meth:`FitPlot.update`
with each new fit (the live canvas, the inspector, a GUI window).

The look follows v2's analysis canvas
(``plumeIR_v2_archive/plotting.py::makeAnalysisCanvas``, line 40): measured
black, model solid red, background dashed red, residual grey, R² in the
lower-right corner.  Was ``plotting/panels.py::FitPanel``, which drew only
from a series state, until 2026-12-10.
"""

from __future__ import annotations

from typing import TYPE_CHECKING

import numpy as np
from matplotlib.lines import Line2D
from matplotlib.ticker import FuncFormatter

from plumeIR.plotting.spectrum import _Y_LABELS
from plumeIR.labels import pretty
from plumeIR.config.objects import EmissionGeometry
from plumeIR.plotting.style import (
    ANNOTATION_SIZE, SPECTRUM_SIZE, add_top_axis, new_figure, style_context,
)

if TYPE_CHECKING:
    from matplotlib.axes import Axes
    from matplotlib.figure import Figure

    from plumeIR.spectra.spectrum import SpectrumType

_WN_LABEL = r"Wavenumber [cm$^{-1}$]"
_C_MEASURED, _C_RESIDUAL = "k", "0.35"
# Fit colours follow v2 (constants.plot_colors): model red, background red
# dashed, so model and background differ by line style as well as colour.
_C_MODEL = "tab:red"
_C_CONTINUUM = "tab:red"
#: Height of the title above the spectrum axes [pt]: clear of the wavelength
#: ticks and label (9 pt each).
_TITLE_PAD = 30.0
#: Name of the dashed line for layer and solar; emission passes "Clear sky
#: model" (:func:`continuum_label`).
BACKGROUND_LABEL = "Background polynomial"


def _power_of_ten(values: np.ndarray) -> int:
    """
    The power of ten to take out of an axis' numbers, 0 for none (as
    ``axes.formatter.limits``: up to 10⁴, down to 10⁻⁴).
    """
    top = np.max(np.abs(values[np.isfinite(values)]), initial=0.0)
    e = int(np.floor(np.log10(top))) if top > 0 else 0
    return e if abs(e) >= 4 else 0


def _with_power(label: str, e: int) -> str:
    """``'Single beam [a.u.]'`` as ``'Single beam [$10^{4}$ a.u.]'``."""
    if not e:
        return label
    head, bracket, unit = label.rpartition("[")
    power = f"$10^{{{e}}}$"
    return f"{head}[{power} {unit}" if bracket else f"{label} [{power}]"


def fit_legend_handles(continuum: str | None = BACKGROUND_LABEL
                       ) -> tuple[list[Line2D], list[str]]:
    """
    The key of a fit plot: measured, model and the dashed reference line,
    named ``continuum`` (``None`` leaves it out).  A layout with several fit
    plots draws them with ``legend=False`` and places this key once.
    """
    handles = [Line2D([], [], color=_C_MEASURED, lw=0.9),
               Line2D([], [], color=_C_MODEL, lw=1.2)]
    labels = ["Measured", "Model"]
    if continuum:
        handles.append(Line2D([], [], color=_C_CONTINUUM, ls="--", lw=0.9))
        labels.append(continuum)
    return handles, labels


class FitPlot:
    """
    A fit drawn into two axes, kept for retuning.

    Creates its artists once; :meth:`update` moves them to a fit.  Create
    and update it inside :func:`~plumeIR.plotting.style.style_context`.

    Parameters
    ----------
    axes : (Axes, Axes)
        The spectra, and the residual beneath (sharing its wavenumber axis).
    title : str
        Title of the spectrum axes, e.g. the window and its range.
    """

    def __init__(self, axes: tuple["Axes", "Axes"], title: str = "") -> None:
        self.ax, self.ax_residual = axes
        ax, ax_residual = axes
        (self._measured,) = ax.plot([], [], color=_C_MEASURED, ls="-",
                                    lw=0.9, label="Measured")
        # Solid red (v2), wider than the measured line.
        (self._model,) = ax.plot([], [], color=_C_MODEL, ls="-",
                                 lw=1.2, label="Model")
        # v2's dashed red background line (bkg): the gas-free continuum, or
        # for emission the clear sky.
        (self._continuum,) = ax.plot([], [], color=_C_CONTINUUM, ls="--",
                                     lw=0.9, label=BACKGROUND_LABEL)
        (self._residual,) = ax_residual.plot([], [], color=_C_RESIDUAL, lw=0.6)
        ax_residual.axhline(0.0, color="k", lw=0.5, zorder=1)
        # At a fixed height: Matplotlib's own runs it through the wavelength
        # label.
        ax.set_title(title, y=1.0, pad=_TITLE_PAD)
        # Goodness of fit inside the plot, anchored to the axes corner (axes
        # coordinates, not data), so it stays put whatever the data do.
        self._metrics = ax.text(0.99, 0.03, "", transform=ax.transAxes,
                                ha="right", va="bottom",
                                fontsize=ANNOTATION_SIZE + 1, zorder=6,
                                bbox=dict(boxstyle="round,pad=0.25", fc="white",
                                          ec="0.6", lw=0.5, alpha=0.85))
        ax.tick_params(labelbottom=False)
        ax_residual.set_xlabel(_WN_LABEL)
        ax.set_ylabel("Spectrum")
        ax_residual.set_ylabel("Residual")
        self._top_axis = False

    def update(self, fit, spec_type: "SpectrumType | None" = None) -> None:
        """
        Show a fit.

        Parameters
        ----------
        fit : FitResult or StoredFit
        spec_type : SpectrumType or None
            Of the spectrum fitted, for the y label ("Spectrum" if ``None``).
        """
        self._measured.set_data(fit.wn, fit.measured)
        self._model.set_data(fit.wn, fit.model)
        cont = getattr(fit, "continuum", None)
        if cont is None:
            self._continuum.set_data([], [])
        else:
            self._continuum.set_data(fit.wn, cont)
        self._residual.set_data(fit.wn, fit.residual)

        # The power of ten goes into the label: above the axes it would sit on
        # the wavelength ticks.
        e = _power_of_ten(np.concatenate([fit.measured, fit.model]))
        self.ax.yaxis.set_major_formatter(FuncFormatter(lambda v, _: f"{v / 10.0 ** e:.10g}"))
        self.ax.set_ylabel(_with_power(_Y_LABELS.get(spec_type, "Spectrum"), e))

        # Wavenumber descending (wavelength ascending), the house convention.
        lo, hi = float(np.min(fit.wn)), float(np.max(fit.wn))
        for a in (self.ax, self.ax_residual):
            a.set_xlim(hi, lo)
            a.relim()
            a.autoscale_view(scalex=False)
        if not self._top_axis:
            add_top_axis(self.ax)
            self._top_axis = True

        # R² only: RMSE is in the spectrum's units, which change from window
        # to window (it stays in results_long.csv).
        text = f"$R^2$ = {fit.r2:.4f}"
        self._metrics.set_text(text if fit.success else "fit FAILED\n" + text)


def _fit_axes(fig: "Figure") -> tuple["Axes", "Axes"]:
    """Spectrum and residual axes, 4:1, sharing the wavenumber axis."""
    gs = fig.add_gridspec(2, 1, height_ratios=[4, 1])
    ax = fig.add_subplot(gs[0])
    return ax, fig.add_subplot(gs[1], sharex=ax)


def plot_fit(fit, axes: tuple["Axes", "Axes"] | None = None, *,
             spec_type: "SpectrumType | None" = None, title: str | None = None,
             legend: bool = True, continuum_label: str = BACKGROUND_LABEL,
             fig: "Figure | None" = None,
             ) -> tuple["Figure", tuple["Axes", "Axes"]]:
    """
    Draw one window's fit of one spectrum.

    Parameters
    ----------
    fit : FitResult or StoredFit
        ``SeriesResults.fits(k)[window]`` for a series' spectrum.
    axes : (Axes, Axes) or None
        Spectrum and residual axes; a new figure (10 × 4.2 in, residual a
        fifth of the height) when ``None``.
    spec_type : SpectrumType or None
        Of the spectrum fitted, for the y label.
    title : str or None
        Title of the spectrum axes; the fit's window label when ``None``.
    legend : bool
        Draw the key: below the figure for a new figure, inside the spectrum
        axes for axes given.  The dashed line is in it only when the fit has
        a background.
    continuum_label : str
        Name of the dashed line: ``"Background polynomial"`` (layer, solar),
        ``"Clear sky model"`` (emission).
    fig : Figure or None
        With ``axes`` ``None``: lay the fit out in this empty figure instead of
        a new one (a window's), as a new figure would be.

    Returns
    -------
    fig : matplotlib.figure.Figure
    axes : (Axes, Axes)
    """
    with style_context():
        own = axes is None
        if own:
            axes = _fit_axes(new_figure(SPECTRUM_SIZE) if fig is None else fig)
        fig = axes[0].figure
        title = fit.window_label if title is None else title
        FitPlot(axes, title=title or "").update(fit, spec_type)
        if legend:
            key = fit_legend_handles(continuum_label if getattr(fit, "continuum", None)
                                     is not None else None)
            if own:
                fig.legend(*key, loc="outside lower center", ncol=3, frameon=False)
            else:
                axes[0].legend(*key, fontsize=ANNOTATION_SIZE + 1)
    return fig, axes


def window_titles(windows: dict) -> dict[str, str]:
    """
    Panel titles per window: ``'FIT0: SO2'``.

    Parameters
    ----------
    windows : dict
        ``FitWindowConfig`` per label (``RunSetup.windows``).
    """
    out = {}
    for label, w in windows.items():
        names = [pretty(t) for t in w.targets]
        out[label] = f"{label}: {', '.join(names)}" if names else label
    return out


def continuum_label(geometry) -> str:
    """Key entry for the dashed reference line of a geometry's fits."""
    if isinstance(geometry, EmissionGeometry):
        return "Clear sky (model)"
    return "Background polynomial"
