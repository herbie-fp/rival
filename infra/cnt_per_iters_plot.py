from collections import Counter

import matplotlib.pyplot as plt
from matplotlib.ticker import MaxNLocator

from plot_common import TOOLS, bars, load_timeline, save

timeline, path = load_timeline()
plt.rcParams.update({"font.size": 12})
fig, ax = plt.subplots(figsize=(4, 3))
fig.tight_layout(pad=2.0)
last_iteration = 0
for tool in TOOLS:
    counts = Counter()
    for name, iteration, count in timeline["convergence"]:
        if name == tool:
            counts[iteration] += count
    iterations = sorted(counts)
    last_iteration = max(last_iteration, max(iterations, default=0))
    bars(ax, tool, iterations, [counts[i] for i in iterations])
if last_iteration:
    ax.set_xlim(0.5, last_iteration + 0.5)
ax.xaxis.set_major_locator(MaxNLocator(integer=True))
ax.ticklabel_format(axis="y", style="sci", scilimits=(0, 5))
ax.set_xlabel("Iteration")
ax.set_ylabel("# of converged points")
save(ax, path, "cnt_per_iters_plot", "Convergence distribution")
