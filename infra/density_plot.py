from collections import Counter

import matplotlib.pyplot as plt

from plot_common import bars, load_timeline, macro, save

timeline, path = load_timeline()
plt.rcParams.update({"font.size": 12})
fig, ax = plt.subplots(figsize=(4, 3))
for tool, key in [("rival", "density"), ("rival-early-exit", "density-early-exit")]:
    if key not in timeline:
        continue
    counts = Counter()
    for precision, count in timeline[key]:
        x = float(precision)
        counts[x - x % 0.05] += count
    xs = sorted(counts)
    bars(ax, tool, [x + 0.025 for x in xs], [counts[x] for x in xs], 0.05)
    if tool == "rival" and counts:
        fraction = sum(counts[x] for x in xs[:4]) / sum(counts.values())
        macro("DensityPercentageOfLowerPrecision", round(100 * fraction, 2))
ax.set_xlabel("Precision (normalized)")
ax.set_ylabel("Number of operations")
save(ax, path, "density_plot", "Density plot")
