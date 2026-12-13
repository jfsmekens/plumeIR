"""
Draw a single measured spectrum.

Replaces the former ``Spectrum.plot`` method, which called ``plt.show()``.
Follows the plot contract (:mod:`plumeIR.plotting`): given no
axes it makes its own figure (no pyplot) and returns ``(fig, ax)``.
"""

from __future__ import annotations

from typing import TYPE_CHECKING

from plumeIR.plotting.style import SPECTRUM_SIZE, add_top_axis, new_figure, style_context
from plumeIR.constants import UNITS
from plumeIR.spectra.spectrum import Spectrum, SpectrumType

if TYPE_CHECKING:
    from matplotlib.axes import Axes
    from matplotlib.figure import Figure


#: Radiance per wavenumber, house style (``Quantity [unit]``, upright units).
_RAD_UNIT = r"[mW m$^{-2}$ sr$^{-1}$ (cm$^{-1}$)$^{-1}$]"

_Y_LABELS: dict[SpectrumType, str] = {
    SpectrumType.SBM:  "Single beam [a.u.]",
    SpectrumType.IFG:  "Interferogram [a.u.]",
    SpectrumType.BBT:  "Brightness temperature [K]",
    SpectrumType.RAD:  f"Radiance\n{_RAD_UNIT}",
    SpectrumType.TRA:  "Transmittance",
    SpectrumType.ABS:  "Absorbance",
    SpectrumType.DIFF: f"Radiance difference\n{_RAD_UNIT}",
}


def plot_spectrum(
    spectrum: Spectrum,
    ax: "Axes | None" = None,
    x_unit: str | None = None,
    title: str | None = None,
    **kwargs,
) -> tuple["Figure", "Axes"]:
    """
    Draw a spectrum.

    Parameters
    ----------
    spectrum : Spectrum
        The spectrum to draw.
    ax : matplotlib.axes.Axes or None
        Axes to draw into; a new figure at the house spectrum size when
        ``None``.
    x_unit : str or None
        ``'wn'`` or ``'wl'``.  If ``None``, uses the spectrum's native
        ``x_unit``.
    title : str or None
        Axes title.  If ``None``, uses the filename and timestamp.
    **kwargs
        Passed to ``ax.plot()`` (default ``color='k'``, ``lw=0.8``).

    Returns
    -------
    fig : matplotlib.figure.Figure
    ax : matplotlib.axes.Axes
    """
    with style_context():
        if ax is None:
            ax = new_figure(SPECTRUM_SIZE).add_subplot()
        _draw_spectrum(spectrum, ax, x_unit, title, **kwargs)
    return ax.figure, ax


def _draw_spectrum(spectrum: Spectrum, ax: "Axes", x_unit: str | None,
                   title: str | None, **kwargs) -> None:
    target_unit = x_unit or spectrum.x_unit
    if target_unit != spectrum.x_unit and {target_unit, spectrum.x_unit} == {"wn", "wl"}:
        x_disp = 1e4 / spectrum.x
    else:
        x_disp = spectrum.x

    kwargs.setdefault("color", "k")
    kwargs.setdefault("lw", 0.8)
    ax.plot(x_disp, spectrum.y, **kwargs)
    ax.set_xlabel(UNITS.get(target_unit, target_unit))
    ax.set_ylabel(_Y_LABELS.get(spectrum.spec_type, "Intensity"))

    if target_unit == "wn":
        # Descending wavenumber (wavelength ascending), converse axis on top.
        ax.set_xlim(x_disp.max(), x_disp.min())
        add_top_axis(ax, units="nm" if x_disp.max() > 10000 else "um")

    if title is None:
        ts = spectrum.timestamp
        ts_str = ts.strftime("%Y-%m-%d %H:%M:%S") if ts else "no timestamp"
        bb_str = (f"  [BB {spectrum.bb_temp:.0f} K]"
                  if spectrum.is_blackbody and spectrum.bb_temp else "")
        name = spectrum.filename.name if spectrum.filename is not None else "spectrum"
        title = f"{name}  —  {ts_str}{bb_str}"
    ax.set_title(title, fontsize=9)
