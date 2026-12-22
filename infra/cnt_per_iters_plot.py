from collections import Counter

import matplotlib.pyplot as plt
import numpy as np

from plot_common import TOOLS, bars, load_timeline, save

timeline, path = load_timeline()
plt.rcParams.update({"font.size": 12})
fig, ax = plt.subplots(figsize=(4, 3))
fig.tight_layout(pad=2.0)
for tool in TOOLS:
    counts = Counter()
    for name, iteration, count in timeline["convergence"]:
        if name == tool:
            counts[iteration] += count
    if tool == "rival-early-exit" and not counts:
        continue
    offset = {"baseline": -0.075, "rival": 0.075, "rival-early-exit": 0.225}[tool]
    iterations = sorted(counts)
    bars(ax, tool, np.array(iterations) + offset, [counts[i] for i in iterations], 0.5)
ax.ticklabel_format(axis="y", style="sci", scilimits=(4, 4))
ax.set_xlabel("Iteration")
ax.set_ylabel("# of converged points")
save(ax, path, "cnt_per_iters_plot", "Convergence distribution")
