"""
The composition analysis of a series on one page.

Off-screen it is ``overview.png``, the whole series; with ``--view`` it is a
window that steps through the analysis's own windows:

    ← / →            previous / next spectrum's window
    PgUp / PgDn      one window width back / forward
    Home / End       first / last
    click            on a time panel: the window around the nearest spectrum
    w / Esc          the whole series

Every other key keeps Matplotlib's meaning.  The ratios are the analysis's
(York lines within its windows, and the pooled ratio), not the quick-look
regressions of the inspector.
"""

from __future__ import annotations

from pathlib import Path

import matplotlib.dates as mdates
import numpy as np
from matplotlib.figure import Figure

from plumeIR._style import ANNOTATION_SIZE, lighten, style_context
from plumeIR.analysis.components import Composition
from plumeIR.analysis.data import is_mass_only
from plumeIR.analysis.report import AnalysisSettings, SeriesAnalysis
from plumeIR.labels import pretty
from plumeIR.plotting.analysis import draw_moving_ratio, limit_to_constrained, ratio_label
from plumeIR.plotting.analysis_state import AnalysisState, _pm
from plumeIR.plotting.components import draw_composition_donut, gas_colors
from plumeIR.plotting.time_axis import format_time_axis, time_values

_HELP = "←/→ spectrum   PgUp/PgDn window   Home/End   click a time   w whole series"
#: Error bars are drawn on a scatter of up to this many points.
MAX_ERROR_BARS = 200
#: Tallest window [inch]; a saved figure may be taller.
MAX_WINDOW_HEIGHT = 9.0


def _two_lines(label: str) -> str:
    """An axis label with its unit on a second line, for the low panels here."""
    return label.replace(" [", "\n[", 1)


def _scaled(v: np.ndarray, err: np.ndarray) -> tuple[np.ndarray, np.ndarray, int]:
    """Values and errors over the power of ten of the largest value, and that power."""
    top = np.nanmax(np.abs(v)) if np.isfinite(v).any() else 0.0
    k = int(np.floor(np.log10(top))) if top >= 1e4 or 0 < top < 1e-3 else 0
    return v * 10.0 ** -k, err * 10.0 ** -k, k


def _power(k: int) -> str:
    return f"10$^{{{k}}}$ " if k else ""


class AnalysisView:
    """
    A series' composition analysis: time panels and scatters per ratio, the
    ratios to quote, the composition.

    Parameters
    ----------
    state : AnalysisState
    interactive : bool
        Open a window (pyplot) with the keys above; otherwise a plain figure,
        moved with ``state`` and :meth:`update`.
    """

    def __init__(self, state: AnalysisState, interactive: bool = False) -> None:
        self.state = state
        self.interactive = interactive
        self._shades: list = []
        n = len(state.species)
        height = 1.2 + 1.4 * (n + 1)
        size = (15.0, max(min(height, MAX_WINDOW_HEIGHT) if interactive else height, 7.0))
        with style_context():
            if interactive:
                import matplotlib.pyplot as plt
                self.fig = plt.figure(figsize=size, layout="constrained")
            else:
                self.fig = Figure(figsize=size, layout="constrained")
            outer = self.fig.add_gridspec(1, 3, width_ratios=[2.3, 1.3, 1.3])
            left = outer[0].subgridspec(n + 1, 1)
            first = self.fig.add_subplot(left[0])
            self.time_axes = [first] + [self.fig.add_subplot(left[i + 1], sharex=first)
                                        for i in range(n)]
            middle = outer[1].subgridspec(n, 1)
            self.scatter_axes = [self.fig.add_subplot(middle[i]) for i in range(n)]
            # A tall saved page keeps the numbers and the donut at its top.
            rows = [1.5, 2.0] + ([2.0] if interactive else [max(size[1] - 7.0, 0.01) / 2])
            right = outer[2].subgridspec(3, 1, height_ratios=rows)
            self._text_ax = self.fig.add_subplot(right[0])
            self.donut_axes = [self.fig.add_subplot(right[i + 1])
                               for i in range(2 if interactive else 1)]
            self.colors = gas_colors(state.analysis.gases)
            self._draw_series()
            self._title = self.fig.suptitle("")
        if interactive:
            canvas = self.fig.canvas
            handler_id = getattr(canvas.manager, "key_press_handler_id", None)
            if handler_id is not None:      # Matplotlib binds the arrows to view history
                canvas.mpl_disconnect(handler_id)
            canvas.mpl_connect("key_press_event", self._on_key)
            canvas.mpl_connect("button_press_event", self._on_click)
            self.fig.supxlabel(_HELP, fontsize=ANNOTATION_SIZE + 1, color="0.35")
        self.update()

    @classmethod
    def from_analysis(cls, analysis: SeriesAnalysis, settings: AnalysisSettings,
                      interactive: bool = False) -> "AnalysisView":
        """The view of an analysis just made."""
        return cls(AnalysisState(analysis, settings), interactive)

    # ------------------------------------------------------------------
    # Drawing
    # ------------------------------------------------------------------

    def _draw_series(self) -> None:
        """What does not change with the window."""
        st = self.state
        ax = self.time_axes[0]
        t, per_minute = time_values(st.comp.time)
        y, _, power = _scaled(*st.comp.column(st.reference))
        ax.plot(t, y, ".", ms=3, color=self.colors[st.reference])
        ax.set_ylabel(_two_lines(f"{pretty(st.reference)} [{_power(power)}molec cm$^{{-2}}$]"), fontsize=ANNOTATION_SIZE)
        format_time_axis(ax, "clock", per_minute)
        for i, (ax, g) in enumerate(zip(self.time_axes[1:], st.species)):
            mr = st.moving[g]
            draw_moving_ratio(ax, mr, color=self.colors[g], width_bar=i == 0)
            pooled, _ = st.pooled(g)
            if np.isfinite(pooled):
                ax.axhline(pooled, color="0.35", ls="-.", lw=1.0, zorder=1)
            limit_to_constrained(ax, [mr], (pooled,))
            ax.set_ylabel(_two_lines(ratio_label(g, st.reference, mass=is_mass_only(g))),
                          fontsize=ANNOTATION_SIZE)
        for ax in self.time_axes[:-1]:
            ax.set_xlabel("")
            ax.tick_params(labelbottom=False)
            ax.xaxis.get_offset_text().set_visible(False)
        self._text_ax.set_axis_off()
        self._text_ax.text(0.0, 1.0, "\n".join(st.summary()), transform=self._text_ax.transAxes,
                           va="top", fontsize=ANNOTATION_SIZE + 1.5, linespacing=1.35)

    def _draw_scatter(self, ax, g: str) -> None:
        st = self.state
        ax.clear()
        x, y, sx, sy = st.points(g)
        # The power of ten goes in the label: an offset above every panel
        # would take its height.
        (x, sx, kx), (y, sy, ky) = _scaled(x, sx), _scaled(y, sy)
        ok = np.isfinite(x) & np.isfinite(y)
        idx = st.indices
        idx = idx[ok[idx]]
        if st.selected is not None:
            rest = ok.copy()
            rest[idx] = False
            ax.plot(x[rest], y[rest], ".", ms=2, color="0.8", zorder=1)
        bars = idx.size <= MAX_ERROR_BARS
        ax.errorbar(x[idx], y[idx], xerr=sx[idx] if bars else None,
                    yerr=sy[idx] if bars else None, fmt="o", ms=2.5, color=self.colors[g],
                    ecolor=lighten(self.colors[g], 0.4), elinewidth=0.6, capsize=0, zorder=2)
        # The points set the axis, not an error bar or a line running off it.
        for set_limits, v in ((ax.set_xlim, x[np.isfinite(x)]), (ax.set_ylim, y[ok])):
            if v.size and v.max() > v.min():
                pad = 0.05 * (v.max() - v.min())
                set_limits(v.min() - pad, v.max() + pad)
        line = st.line(g)
        pooled, _ = st.pooled(g)
        if idx.size:
            ends = np.array([x[idx].min(), x[idx].max()])
            k = 10.0 ** (kx - ky)
            if np.isfinite(line.slope):
                ax.plot(ends, line.intercept * 10.0 ** -ky + line.slope * k * ends, color="k",
                        lw=1.2, zorder=3)
            if np.isfinite(pooled):
                ax.plot(ends, y[idx].mean() + pooled * k * (ends - x[idx].mean()), color="0.35",
                        ls="-.", lw=1.0, zorder=3)
        which = "series line" if st.selected is None else "window"
        ax.text(0.02, 0.95, f"{which} {_pm(line.slope, line.slope_err)} (—)\n"
                f"pooled {pooled:.4g} (-·-)", transform=ax.transAxes, va="top",
                fontsize=ANNOTATION_SIZE, zorder=4,
                bbox=dict(facecolor="w", edgecolor="none", alpha=0.7, pad=1))
        unit = "g m$^{-2}$" if st.moving[g].mass else "molec cm$^{-2}$"
        ax.set_ylabel(_two_lines(f"{pretty(g)} [{_power(ky)}{unit}]"), fontsize=ANNOTATION_SIZE)
        # The x axis is every panel's, but for a ratio by mass, in g m⁻².
        if g == st.species[-1] or st.moving[g].mass != st.moving[st.species[-1]].mass:
            ax.set_xlabel(f"{pretty(st.reference)} [{_power(kx)}{unit}]")
        else:
            ax.tick_params(labelbottom=False)

    def _draw_donut(self, ax, window: bool) -> None:
        st = self.state
        ax.clear()
        ax.set_axis_off()
        if window and st.selected is None:
            return
        c = st.analysis.composition
        if window:
            c = Composition(reference=st.reference, ratios=st.fractions(), fit=None)
        col = "mass_fraction" if st.mass else "fraction"
        kind = "mass" if st.mass else "molar"
        ax.set_title(f"{'Window' if window else 'Series'}, {kind} fractions", fontsize=9)
        if not (c.ratios[col] > 0).any():
            ax.text(0.5, 0.5, "no composition:\ntoo few spectra with every species",
                    transform=ax.transAxes, ha="center", va="center",
                    fontsize=ANNOTATION_SIZE + 1)
            return
        draw_composition_donut(ax, c, colors=self.colors, mass=st.mass, warn=False)

    def update(self) -> None:
        """Redraw for the state's selection."""
        st = self.state
        with style_context():
            for shade in self._shades:
                shade.remove()
            self._shades = []
            if st.selected is not None:
                t, _ = time_values(st.comp.time)
                idx = st.indices
                self._shades = [ax.axvspan(t[idx[0]], t[idx[-1]], color="0.5", alpha=0.25,
                                           lw=0, zorder=0) for ax in self.time_axes]
            for ax, g in zip(self.scatter_axes, st.species):
                self._draw_scatter(ax, g)
            for i, ax in enumerate(self.donut_axes):
                self._draw_donut(ax, window=i == 1)
            self._title.set_text(st.title())
            if self.interactive:
                self.fig.canvas.draw_idle()

    # ------------------------------------------------------------------
    # Moving
    # ------------------------------------------------------------------

    def key(self, name: str) -> bool:
        """Act on a key; whether it is one of the view's."""
        st = self.state
        actions = {"right": lambda: st.step(1), "left": lambda: st.step(-1),
                   "pagedown": lambda: st.step_window(1), "pageup": lambda: st.step_window(-1),
                   "home": lambda: st.select(0), "end": lambda: st.select(len(st) - 1),
                   "w": lambda: st.select(None), "escape": lambda: st.select(None)}
        if name not in actions:
            return False
        actions[name]()
        self.update()
        return True

    def click(self, ax, x: float) -> bool:
        """Select the window at ``x`` of a time panel; whether ``ax`` is one."""
        if ax not in self.time_axes:
            return False
        clock = not self.state.comp.time.isna().any()
        self.state.select(self.state.nearest(
            mdates.num2date(x).replace(tzinfo=None) if clock else x))
        self.update()
        return True

    def _on_key(self, event) -> None:
        if not self.key(event.key):
            from matplotlib.backend_bases import key_press_handler
            key_press_handler(event, event.canvas, getattr(event.canvas, "toolbar", None))

    def _on_click(self, event) -> None:
        toolbar = getattr(event.canvas, "toolbar", None)
        if event.button != 1 or event.xdata is None or getattr(toolbar, "mode", ""):
            return                         # outside, or zooming or panning
        self.click(event.inaxes, event.xdata)

    # ------------------------------------------------------------------

    def save(self, path: Path, dpi: int | None = None) -> Path:
        """Write the page as it stands."""
        with style_context():
            self.fig.savefig(path, dpi=dpi)
        return path

    def hold(self) -> None:
        """Keep the window open until the user closes it (blocks)."""
        if self.interactive:
            import matplotlib.pyplot as plt
            try:
                plt.show()
            except KeyboardInterrupt:
                pass
            finally:
                plt.close(self.fig)
