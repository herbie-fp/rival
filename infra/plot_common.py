import argparse
import json
from pathlib import Path

import matplotlib.pyplot as plt

TOOLS = {"baseline": "green", "rival": "red", "rival-early-exit": "tab:blue"}


def load_timeline():
    parser = argparse.ArgumentParser()
    parser.add_argument("-t", "--timeline", default="report/timeline.json")
    parser.add_argument("-o", "--output-path", "--output-path-valid", type=Path, default=Path("report"))
    args = parser.parse_args()
    with open(args.timeline) as f:
        return json.load(f), args.output_path


def bars(ax, tool, xs, ys, width, label=True):
    style = {"color": TOOLS[tool], "width": width}
    if label:
        style["label"] = tool
    if tool == "baseline":
        style.update(alpha=1, hatch="/")
    elif tool == "rival":
        style.update(alpha=0.7)
    else:
        style.update(facecolor="none", edgecolor=TOOLS[tool], hatch="\\")
    ax.bar(xs, ys, **style)


def save(ax, path, name, title):
    ax.yaxis.grid(True, linestyle="-", which="major", color="grey", alpha=0.3)
    ax.legend()
    fig = ax.figure
    if name != "ratio_plot_iter":
        fig.tight_layout()
    ax.set_title(title)
    fig.tight_layout()
    fig.savefig(path / (name + ".png"))
    plt.close(fig)


def macro(name, value):
    print("\\newcommand{\\" + name + "}{" + str(value) + "}")
