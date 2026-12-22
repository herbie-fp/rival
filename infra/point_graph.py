from collections import Counter

import matplotlib.pyplot as plt
import numpy as np

from plot_common import TOOLS, load_timeline, macro

timeline, path = load_timeline()
counts = Counter()
times = Counter()
for elapsed, _, _, status, count in timeline["outcomes"]:
    counts[status] += count
    times[status] += elapsed / 1000

tools = list(TOOLS)
fig, ax = plt.subplots(figsize=(4, 3.5))
bottom = np.zeros(len(tools))
for kind, label, color in [("zero", "zero", "tab:blue"), ("real", "non-zero", "tab:orange"),
                           ("inf", "infinite", "tab:green")]:
    values = [counts[f"{kind}-{tool}"] for tool in tools]
    ax.bar(range(len(tools)), values, bottom=bottom, label=label, color=color)
    for i, value in enumerate(values):
        if value > 300:
            ax.text(i, bottom[i] + value / 2, str(value), ha="center", va="center")
    bottom += values

for tool in tools:
    name = tool.title().replace("-", "")
    macro(name + "Zeros", counts["zero-" + tool])
    macro(name + "NonZero", counts["real-" + tool])
    macro(name + "Infinities", counts["inf-" + tool])
    macro(name + "ExitCnt", counts["exit-" + tool])
    macro(name + "ExitTime", round(times["exit-" + tool], 2))
    if tool != "rival" and times["exit-rival"]:
        macro("RivalExitTimeto" + name, round(times["exit-" + tool] / times["exit-rival"], 2))
macro("SamplingInfiniteDifference", counts["inf-rival"] - counts["inf-baseline"])
for i, tool in enumerate(tools):
    infinities = counts["inf-" + tool]
    delta = infinities - counts["inf-baseline"]
    difference = "" if tool == "baseline" else f" ({delta:+,})"
    label = f"{int(bottom[i])}\n{infinities:,} inf{difference}"
    ax.annotate(label, (i, bottom[i]), xytext=(0, 4),
                textcoords="offset points", ha="center", fontsize=8)
ax.set_xticks(range(len(tools)), tools)
ax.set_xlabel("Tool")
ax.set_ylabel("Number of points")
ax.set_ylim(0, max(1, max(bottom)) * 1.5)
ax.legend(loc="upper center", ncol=3, fontsize=8)
ax.yaxis.grid(True, linestyle="-", which="major", color="grey", alpha=0.3)
fig.tight_layout()
fig.savefig(path / "point_graph.png")
