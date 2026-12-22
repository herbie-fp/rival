import matplotlib.pyplot as plt
import numpy as np

from plot_common import TOOLS, bars, load_timeline, save

timeline, path = load_timeline()
bins = 2 ** np.arange(5, 17)
plt.rcParams.update({"font.size": 11})
for group in ("valid", "all"):
    fig, ax = plt.subplots(figsize=(6.5, 2.75))
    for tool in TOOLS:
        key = f"mixsample-{tool}-{group}"
        if key not in timeline:
            continue
        samples = timeline[key]
        tuning = sum(t for t, op, _ in samples if op == "adjust") / 1000
        operations = [(p, t / 1000) for t, op, p in samples if op != "adjust"]
        times, _ = np.histogram([p for p, _ in operations], bins, weights=[t for _, t in operations])
        tuning = round(tuning, 2)
        bars(ax, tool, np.arange(len(bins)) + 0.5, [*times, tuning], width=0.45, spacing=0.2)
    ax.set_xticks([*range(len(bins) - 1), len(bins) - 0.5],
                  [f"$2^{{{i}}}$" for i in range(5, 16)] + ["tuning"])
    ax.margins(x=0.02)
    ax.set_xlabel("Precision (number of bits)")
    ax.set_ylabel("Seconds spent")
    save(ax, path, "histogram_" + group, "Histogram for valid points" if group == "valid" else "Histogram for all the points")
