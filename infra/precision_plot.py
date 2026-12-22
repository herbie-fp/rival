import matplotlib.pyplot as plt
import matplotlib.ticker as ticker
import numpy as np

from plot_common import TOOLS, bars, load_timeline

timeline, path = load_timeline()
rows = timeline["precision-by-uniform"]
means = {(tool, bits): mean for tool, bits, mean in rows}
levels = sorted({bits for _, bits, _ in rows})

plt.rcParams.update({"font.size": 12})
fig, ax = plt.subplots(figsize=(4, 3))
if levels:
    x = np.arange(len(levels))
    for tool, offset in zip(TOOLS, [-0.175, 0, 0.175]):
        bars(ax, tool, x + offset, [means[tool, bits] for bits in levels], 0.4)
    ax.set_yscale("symlog", base=2, linthresh=1)
    ax.yaxis.set_major_locator(ticker.LogLocator(base=2))
    stride = 2 if len(levels) > 5 else 1
    ax.set_xticks(x[::stride], levels[::stride])
    ax.set_xlabel("True uniform precision (bits)")
    ax.set_ylabel("Avg. precision (bits)")
    ax.yaxis.grid(color="grey", alpha=0.3)
    ax.legend(fontsize=9)
else:
    ax.text(0.5, 0.5, "No shared tuned points", transform=ax.transAxes, ha="center")
    ax.set_axis_off()
ax.set_title("Average instruction precision")
fig.tight_layout()
fig.savefig(path / "precision_plot.png")
