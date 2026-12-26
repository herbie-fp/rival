from collections import Counter

import matplotlib.pyplot as plt
from matplotlib.ticker import PercentFormatter

from plot_common import LINE_COLORS, load_timeline

timeline, path = load_timeline()
styles = {"rival": "-.", "baseline": "--", "rival-early-exit": ":"}
counts = {tool: Counter() for tool in styles}
for tool, bits, count in timeline["density"]:
    counts[tool][bits] += count

plt.rcParams.update({"font.size": 12})
fig, ax = plt.subplots(figsize=(4, 3))
for tool, style in styles.items():
    total = sum(counts[tool].values())
    if not total:
        continue
    xs, ys = [53], [0]
    cumulative = 0
    for bits, count in sorted(counts[tool].items()):
        cumulative += count
        xs.append(bits)
        ys.append(cumulative / total)
    ax.step(xs + [32256], ys + [1], where="post", color=LINE_COLORS[tool], linestyle=style,
            linewidth=2, label=tool)

ax.set_xscale("log", base=2)
ax.set_xticks([2**exponent for exponent in range(6, 15)])
ax.set_xlim(53, 32256)
ax.set_ylim(0, 1)
ax.yaxis.set_major_formatter(PercentFormatter(xmax=1))
ax.set_xlabel("Precision (bits)")
ax.set_ylabel("Fraction of operations")
ax.grid(color="grey", alpha=0.3)
if ax.lines:
    ax.legend()
else:
    ax.text(0.5, 0.5, "No shared tuned points", transform=ax.transAxes, ha="center")
ax.set_title("Density CDF")
fig.tight_layout()
fig.savefig(path / "density_cdf_plot.png")
