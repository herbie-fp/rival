import matplotlib.pyplot as plt
import matplotlib.ticker as ticker
import numpy as np

from plot_common import TOOLS, bars, load_timeline, save, uniform_precision_labels

timeline, path = load_timeline()
rows = timeline["precision-by-uniform"]
means = {(tool, iteration): mean for tool, iteration, mean in rows}
levels = sorted({iteration for _, iteration, _ in rows})

plt.rcParams.update({"font.size": 12})
fig, ax = plt.subplots(figsize=(4, 3))
if levels:
    x = np.arange(len(levels))
    for tool in TOOLS:
        bars(ax, tool, x, [means[tool, iteration] for iteration in levels])
    ax.set_yscale("symlog", base=2, linthresh=1)
    ax.yaxis.set_major_locator(ticker.LogLocator(base=2))
    stride = 2 if len(levels) > 5 else 1
    ax.set_xticks(x[::stride], uniform_precision_labels(levels[::stride]))
    ax.set_xlabel("True uniform precision (bits)")
    ax.set_ylabel("Avg. precision (bits)")
    save(ax, path, "precision_plot", "Average instruction precision")
else:
    ax.text(0.5, 0.5, "No shared tuned points", transform=ax.transAxes, ha="center")
    ax.set_axis_off()
    fig.tight_layout()
    fig.savefig(path / "precision_plot.png")
