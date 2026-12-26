from collections import Counter

import matplotlib.pyplot as plt
import numpy as np

from plot_common import load_timeline

timeline, path = load_timeline()
counts = Counter({(tool, category): count for tool, category, count in timeline["points"]})

tools = ["baseline", "rival-early-exit", "rival"]
fig, ax = plt.subplots(figsize=(4, 3.5))
bottom = np.zeros(len(tools))
for kind, label, color in [("zero", "zero", "tab:blue"), ("nonzero", "non-zero", "tab:orange"),
                           ("infinite", "infinite", "tab:green")]:
    values = [counts[tool, kind] for tool in tools]
    ax.bar(range(len(tools)), values, width=0.62, bottom=bottom, label=label, color=color)
    for i, value in enumerate(values):
        if value > 300:
            ax.text(i, bottom[i] + value / 2, str(value), ha="center", va="center")
    bottom += values

for i, tool in enumerate(tools):
    infinities = counts[tool, "infinite"]
    delta = infinities - counts["baseline", "infinite"]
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
