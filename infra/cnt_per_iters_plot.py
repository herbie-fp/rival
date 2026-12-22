from collections import Counter

import matplotlib.pyplot as plt

from plot_common import TOOLS, iteration_bars, load_timeline, save

timeline, path = load_timeline()
plt.rcParams.update({"font.size": 12})
fig, ax = plt.subplots(figsize=(4, 3))
fig.tight_layout(pad=2.0)
series = {tool: Counter() for tool in TOOLS}
for tool, iteration, count in timeline["convergence"]:
    if tool in series:
        series[tool][iteration] += count
iteration_bars(ax, series)
ax.ticklabel_format(axis="y", style="sci", scilimits=(4, 4))
ax.set_ylabel("# of converged points")
save(ax, path, "cnt_per_iters_plot", "Convergence distribution", title_size="large")
