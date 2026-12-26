import argparse
import json
from pathlib import Path

import matplotlib.pyplot as plt

TOOLS = {"rival-early-exit": "darkgrey", "baseline": "green", "rival": "red"}
LINE_COLORS = {**TOOLS, "rival-early-exit": "dimgrey"}
HATCHES = {"rival-early-exit": "\\", "baseline": "/"}


def load_timeline():
    parser = argparse.ArgumentParser()
    parser.add_argument("-t", "--timeline", default="report/timeline.json")
    parser.add_argument("-o", "--output-path", "--output-path-valid", type=Path, default=Path("report"))
    args = parser.parse_args()
    with open(args.timeline) as f:
        return json.load(f), args.output_path


def bars(ax, tool, xs, ys, *, width=0.4, spacing=0.175):
    offset = (list(TOOLS).index(tool) - 1) * spacing
    ax.bar([x + offset for x in xs], ys, width=width, color=TOOLS[tool],
           label=tool, hatch=HATCHES.get(tool))


def iteration_bars(ax, series):
    iterations = sorted({i for values in series.values() for i in values})
    positions = {i: x for x, i in enumerate(iterations, start=1)}
    for tool, values in series.items():
        bars(ax, tool, [positions[i] for i in values], list(values.values()))
    ax.set_xticks(list(positions.values()), [str(i) if i % 2 == 0 else " " for i in iterations])
    ax.set_xlabel("Iteration")


def save(ax, path, name, title, *, title_size=None):
    ax.yaxis.grid(True, linestyle="-", which="major", color="grey", alpha=0.3)
    fig = ax.figure
    ax.legend()
    ax.set_title(title, fontsize=title_size or (plt.rcParams["font.size"] if ax.containers else 11))
    fig.tight_layout()
    fig.savefig(path / (name + ".png"))
    plt.close(fig)


def uniform_precision_labels(iterations):
    # Nominal 64-bit starting precision, doubled on each baseline reevaluation.
    return [f"$2^{{{6 + iteration}}}$" for iteration in iterations]
