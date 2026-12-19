"""Plot theme used by the three manuscript figure producers."""
import os

os.environ.setdefault("MPLCONFIGDIR", "/tmp/skill-diffusion-matplotlib")

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D


COLORS = {"Cognitive": "#0072B2", "Physical": "#E65C00"}
MARKERS = {"Cognitive": "o", "Physical": "D"}
STYLES = {"Cognitive": "-", "Physical": (0, (5, 2))}
LABELS = {"Cognitive": "Socio-cognitive", "Physical": "Sensory-physical"}

plt.rcParams.update({
    "font.family": "Liberation Sans",
    "font.size": 8.5,
    "axes.titlesize": 9.5,
    "axes.labelsize": 9,
    "xtick.labelsize": 8,
    "ytick.labelsize": 8,
    "pdf.fonttype": 42,
    "ps.fonttype": 42,
    "savefig.facecolor": "white",
})


def legend_handles(*, markers: bool) -> list[Line2D]:
    return [Line2D([0], [0], color=COLORS[d], linestyle=STYLES[d],
                   linewidth=1.75, marker=MARKERS[d] if markers else None,
                   markersize=4.0, markerfacecolor="white",
                   markeredgewidth=1.3, label=LABELS[d])
            for d in ("Cognitive", "Physical")]




def style(ax):
    ax.set_axisbelow(True);ax.grid(axis='y',color='#E9EEF2',lw=.5)
    ax.spines[['top','right']].set_visible(False)
    for side in ('left','bottom'):ax.spines[side].set_color('#43515A');ax.spines[side].set_linewidth(.65)
    ax.tick_params(length=3,width=.65)

