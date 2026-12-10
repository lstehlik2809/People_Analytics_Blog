"""Draw the article figures from the saved model summaries (run after summarize.py)."""

from pathlib import Path

import matplotlib as mpl
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.ticker import FuncFormatter
import numpy as np
import pandas as pd
from scipy.stats import norm

from data import TRAITS

RESULTS = Path(__file__).resolve().parent / "results"
PAPER = "#FCFBF8"
INK = "#182C33"
MUTED = "#495D64"
RULE = "#D6DEDC"
TEAL = "#006E69"
Z = norm.ppf(0.975)
HEADLINES = [
    ("Extraversion", "Conscientiousness"),
    ("Conscientiousness", "Agreeableness"),
    ("Neuroticism", "Conscientiousness"),
]
mpl.rcParams.update(
    {
        "figure.facecolor": PAPER,
        "axes.facecolor": PAPER,
        "text.color": INK,
        "axes.labelcolor": INK,
        "xtick.color": MUTED,
        "ytick.color": MUTED,
        "font.family": "DejaVu Sans",
        "font.size": 13,
        "savefig.dpi": 165,
    }
)


def percent(log_multiplier):
    """Percent difference in the prompt odds ratio per SD higher human score."""
    return 100 * np.expm1(log_multiplier)


def percent_tick(x, _):
    return f"{x:g}%".replace("-", "−")


def axis_style(ax):
    ax.spines[:].set_visible(False)
    ax.tick_params(length=0)
    ax.xaxis.set_major_formatter(FuncFormatter(percent_tick))
    ax.set_axisbelow(True)
    ax.grid(axis="x", color=RULE, lw=0.8)
    ax.axvline(0, color=MUTED, lw=1.3, zorder=1)


def creator_intervals():
    all_pairs = pd.read_csv(RESULTS / "benchmark.csv").set_index(["human", "ai"])
    selected = all_pairs.loc[HEADLINES]
    fig = plt.figure(figsize=(11.4, 6.65))
    fig.text(
        0.045, 0.92, "The same estimates, with wider intervals", size=27, weight="bold"
    )
    fig.text(
        0.045,
        0.853,
        "Three pairings highlighted by Ju and Aral in their ad-quality results",
        color=MUTED,
        size=15,
    )

    ax = fig.add_axes([0.445, 0.30, 0.505, 0.46])
    positions = np.array([2, 1, 0])
    axis_style(ax)
    ax.set(
        xlim=(-24, 5), ylim=(-0.55, 2.45), yticks=[], xticks=[-20, -15, -10, -5, 0, 5]
    )
    ax.tick_params(axis="x", labelsize=12)
    ax.set_xlabel("Change in the prompt odds ratio¹", size=13, labelpad=9)

    label_y = lambda y: 0.30 + 0.46 * (y + 0.55) / 3.0
    fig.text(0.045, 0.774, "HUMAN TRAIT", color=MUTED, weight="bold", size=10)
    fig.text(0.248, 0.774, "AI PROMPT TRAIT", color=MUTED, weight="bold", size=10)

    for ((human, ai), row), y in zip(selected.iterrows(), positions):
        fig.text(0.045, label_y(y), human, va="center", size=13)
        fig.text(0.248, label_y(y), ai, va="center", size=13)
        for key, offset, c, marker, filled in [
            ("independent_se", 0.13, MUTED, "o", False),
            ("creator_se", -0.13, TEAL, "s", True),
        ]:
            left, right = percent(row.beta + np.array([-1, 1]) * Z * row[key])
            ax.plot(
                [left, right], [y + offset] * 2, color=c, lw=2.7, solid_capstyle="round"
            )
            ax.plot(
                percent(row.beta),
                y + offset,
                marker,
                ms=7,
                mec=c,
                mfc=c if filled else PAPER,
                mew=1.5,
            )

    # The counts concern all comparisons; the whiskers above are pointwise.
    handles = [
        Line2D(
            [],
            [],
            lw=2.5,
            color=MUTED,
            marker="o",
            markerfacecolor=PAPER,
            label="Original 95% CI",
        ),
        Line2D(
            [], [], lw=2.5, color=TEAL, marker="s", label="Creator-clustered 95% CI"
        ),
    ]
    fig.legend(
        handles=handles,
        loc="center right",
        bbox_to_anchor=(0.96, 0.795),
        frameon=False,
        ncol=2,
        fontsize=11,
        handlelength=1.8,
        columnspacing=1.5,
    )
    passed = [(all_pairs[f"{m}_q"] < 0.05).sum() for m in ("independent", "creator")]
    fig.text(
        0.045,
        0.174,
        f"Across all 25 tests, {passed[0]} passed the 5% false discovery rate threshold "
        f"originally and {passed[1]} with clustering.",
        size=13.1,
        weight="bold",
    )
    fig.text(
        0.045,
        0.105,
        "¹ Odds of a higher ad-quality rating with the high vs. low prompt, per one SD higher human trait. Zero = unchanged odds ratio.",
        size=10.6,
        color=MUTED,
    )
    fig.text(
        0.045,
        0.051,
        "Ju & Aral (2026), OSF data. Intervals are pointwise. Counts use the Benjamini–Hochberg adjustment.",
        size=10.6,
        color=MUTED,
    )
    fig.savefig(RESULTS / "creator-intervals.png")
    plt.close(fig)


def pooled_interactions():
    pairs = pd.read_csv(RESULTS / "interactions-0.3.csv").set_index(["human", "ai"])
    fig = plt.figure(figsize=(10.7, 9.0))
    fig.text(0.045, 0.94, "Where do the 25 pairings land?", size=27, weight="bold")
    fig.text(
        0.045,
        0.892,
        "In the multilevel model, every 95% credible interval includes zero.",
        color=MUTED,
        size=15,
    )
    fig.text(
        0.045,
        0.845,
        "Panel = human trait     •     Row = AI prompt trait",
        color=MUTED,
        size=12,
    )
    gs = fig.add_gridspec(
        3, 2, left=0.219, right=0.95, top=0.79, bottom=0.15, hspace=0.65, wspace=0.28
    )
    for i, human in enumerate(TRAITS):
        row, col = divmod(i, 2)
        ax = fig.add_subplot(gs[row, col])
        y = np.arange(5)[::-1]
        data = pairs.loc[human].loc[TRAITS]
        ends = percent(data[["low", "median", "high"]])
        ax.hlines(y, ends.low, ends.high, color=TEAL, lw=2.6)
        ax.scatter(ends["median"], y, color=TEAL, s=22, zorder=3)
        axis_style(ax)
        ax.set(xlim=(-6.2, 6.2), ylim=(-0.5, 4.65), xticks=[-5, 0, 5])
        ax.set_yticks(y, TRAITS if col == 0 else [])
        ax.tick_params(axis="y", labelsize=12, pad=9)
        ax.tick_params(axis="x", labelsize=11, pad=5)
        ax.set_title(human, loc="left", fontsize=15, weight="bold", pad=5)
    fig.text(0.629, 0.278, "Reading the scale", size=13, weight="bold")
    fig.text(0.629, 0.248, "At −5%, the high-vs-low prompt odds", size=11, color=MUTED)
    fig.text(
        0.629, 0.224, "ratio for a higher ad rating is 5% smaller", size=11, color=MUTED
    )
    fig.text(0.629, 0.200, "per one SD higher human trait.", size=11, color=MUTED)
    fig.text(
        0.045,
        0.071,
        "Dots show posterior medians. Lines show 95% equal-tail credible intervals for the percent change",
        size=11,
        color=MUTED,
    )
    fig.text(
        0.045,
        0.046,
        "in the high-vs-low prompt odds ratio per one SD higher human trait. Data from Ju & Aral (2026), OSF.",
        size=11,
        color=MUTED,
    )
    fig.savefig(RESULTS / "pooled-interactions.png")
    plt.close(fig)


if __name__ == "__main__":
    creator_intervals()
    pooled_interactions()
