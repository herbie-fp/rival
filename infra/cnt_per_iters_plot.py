from collections import Counter

import matplotlib.pyplot as plt
import numpy as np

from plot_common import TOOLS, bars, load_timeline, macro, save

timeline, path = load_timeline()
plt.rcParams.update({"font.size": 12})
fig, ax = plt.subplots(figsize=(4, 3))
fig.tight_layout(pad=2.0)
for tool in TOOLS:
    counts = Counter()
    for _, iteration, precision, status, count in timeline["outcomes"]:
        if status == "valid-" + tool:
            if tool == "baseline" and precision > 63:
                counts[precision] += count
            elif tool != "baseline" and iteration > 0:
                counts[iteration] += count
    if tool == "rival-early-exit" and not counts:
        continue
    counts = dict(enumerate((counts[x] for x in sorted(counts)), 1))
    offset = {"baseline": 0.925, "rival": 1.075, "rival-early-exit": 1.225}[tool]
    bars(ax, tool, np.arange(len(counts)) + offset, list(counts.values()), 0.5)
    if counts:
        for i, ordinal in enumerate(["First", "Second"], 1):
            fraction = sum(counts.get(j, 0) for j in range(1, i + 1)) / sum(counts.values())
            macro(tool.title().replace("-", "") + ordinal + "IterConvergence", round(100 * fraction, 2))
ax.ticklabel_format(axis="y", style="sci", scilimits=(4, 4))
ax.set_xlabel("Iteration")
ax.set_ylabel("# of converged points")
save(ax, path, "cnt_per_iters_plot", "Convergence distribution")
