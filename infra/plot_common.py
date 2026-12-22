import argparse
import json
from pathlib import Path

import matplotlib.pyplot as plt

TOOLS = {"baseline": "green", "rival-early-exit": "blue", "rival": "red"}


def load_timeline():
    parser = argparse.ArgumentParser()
    parser.add_argument("-t", "--timeline", default="report/timeline.json")
    parser.add_argument("-o", "--output-path", "--output-path-valid", type=Path, default=Path("report"))
    args = parser.parse_args()
    with open(args.timeline) as f:
        return json.load(f), args.output_path


def bars(ax, tool, xs, ys):
    offset = (list(TOOLS).index(tool) - 1) * 0.25
    ax.bar([x + offset for x in xs], ys, width=0.20, color=TOOLS[tool], label=tool,
           hatch="/" if tool == "baseline" else None, alpha=0.7 if tool == "rival" else 1)


def save(ax, path, name, title):
    ax.yaxis.grid(True, linestyle="-", which="major", color="grey", alpha=0.3)
    fig = ax.figure
    if ax.containers:
        ax.legend(loc="lower center", bbox_to_anchor=(0.5, 1), ncol=3, frameon=False,
                  fontsize=8, columnspacing=1.2, handlelength=1.5)
        ax.set_title(title, pad=22)
    else:
        ax.legend(fontsize=9)
        ax.set_title(title, fontsize=11)
    fig.tight_layout()
    fig.savefig(path / (name + ".png"))
    plt.close(fig)


def uniform_precision_labels(iterations):
    # Nominal 64-bit starting precision, doubled on each baseline reevaluation.
    return [f"$2^{{{6 + iteration}}}$" for iteration in iterations]
