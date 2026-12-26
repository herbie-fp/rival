from collections import Counter, defaultdict

import matplotlib.pyplot as plt

from plot_common import LINE_COLORS, load_timeline, save, uniform_precision_labels


def speed_plot(rows, path):
    times = defaultdict(Counter)
    baseline = defaultdict(Counter)
    for tool, iteration, baseline_iteration, elapsed, reference, _ in rows:
        if iteration >= 1 and baseline_iteration >= 1:
            times[tool][baseline_iteration] += elapsed
            baseline[tool][baseline_iteration] += reference

    fig, ax = plt.subplots(figsize=(4, 2.5))
    keys = sorted(set(times["rival"]) | set(times["rival-early-exit"]))

    def plot(tool, style, linewidth=2.0):
        paired = "rival" if tool == "baseline" else tool
        xs = sorted(times[paired])
        if not xs:
            return
        # Both timings cover the same points, so their counts cancel.
        elapsed = baseline[paired] if tool == "baseline" else times[paired]
        ratios = [baseline[paired][x] / elapsed[x] if elapsed[x] and baseline[paired][x]
                  else float("nan") for x in xs]
        ax.plot([keys.index(x) for x in xs], ratios, style,
                linewidth=linewidth, color=LINE_COLORS[tool], label=tool)

    plot("rival-early-exit", "s-", linewidth=2.5)
    plot("baseline", "-")
    plot("rival", ".-")
    ax.set_ylabel("Ratio")
    ax.set_xlabel("True uniform precision")
    ax.set_xticks(range(len(keys)), uniform_precision_labels(keys))
    save(ax, path, "ratio_plot_precision_base_norm", "Ratio plot per precision, Baseline normalized")


timeline, path = load_timeline()
speed_plot(timeline["speed"], path)
