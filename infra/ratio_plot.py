from collections import Counter, defaultdict

import matplotlib.pyplot as plt

from plot_common import load_timeline, save


def speed_plot(outcomes, path):
    times = defaultdict(Counter)
    points = defaultdict(Counter)
    for elapsed, iteration, precision, status, count in outcomes:
        if iteration >= 1:
            times[status][precision] += elapsed
            points[status][precision] += count

    fig, ax = plt.subplots(figsize=(4, 2.5))
    keys = sorted(set(times["valid-baseline"]) | set(times["baseline-for-early-exit"]))

    def plot(tool, reference, style, color, label):
        xs = sorted(times[tool])
        if not xs:
            return
        def speed(name, x):
            return points[name][x] / times[name][x] * 1000 if times[name][x] else float("nan")
        ratios = [speed(tool, x) / speed(reference, x) for x in xs]
        ax.plot([keys.index(x) for x in xs], ratios,
                style, linewidth=2.0, color=color, label=label)

    plot("valid-rival", "valid-baseline", ".-", "r", "rival")
    plot("valid-baseline", "valid-baseline", "--", "g", "baseline")
    plot("valid-rival-early-exit", "baseline-for-early-exit", ".-", "b", "rival-early-exit")
    ax.set_ylabel("Ratio")
    ax.set_xlabel("True uniform precision")
    ax.set_xticks(range(len(keys)), [f"$2^{{{i+7}}}$" for i in range(len(keys))])
    save(ax, path, "ratio_plot_precision_base_norm", "Ratio plot per precision, Baseline normalized")


timeline, path = load_timeline()
speed_plot(timeline["outcomes"], path)
