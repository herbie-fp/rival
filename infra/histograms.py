import matplotlib.pyplot as plt
import numpy as np

from plot_common import TOOLS, bars, load_timeline, macro, save

timeline, path = load_timeline()
bins = 2 ** np.arange(5, 17)
plt.rcParams.update({"font.size": 11})
for group in ("valid", "all"):
    fig, ax = plt.subplots(figsize=(6.5, 2.75 if group == "valid" else 2.0))
    totals = {}
    for tool in TOOLS:
        key = f"mixsample-{tool}-{group}"
        if key not in timeline:
            continue
        samples = timeline[key]
        tuning = sum(t for t, op, _ in samples if op == "adjust") / 1000
        operations = [(p, t / 1000) for t, op, p in samples if op != "adjust"]
        times, _ = np.histogram([p for p, _ in operations], bins, weights=[t for _, t in operations])
        totals[tool] = times.sum()
        tuning = round(tuning, 2)
        offset = {"baseline": -0.1, "rival": 0.1, "rival-early-exit": 0.3}[tool]
        bars(ax, tool, np.arange(len(bins)) + (0.5 + offset), [*times, 0], 0.6)
        totals_tuning = np.zeros(len(bins))
        totals_tuning[-1] = tuning
        bars(ax, tool, np.arange(len(bins)) + offset, totals_tuning, 0.6, label=False)
        if group == "valid" and tool == "rival":
            macro("TuningTime", round(tuning, 2))
            if totals[tool]:
                macro("TuningTimePercentage", round(100 * tuning / totals[tool], 1))
            if totals["baseline"]:
                macro("RivalSpeedupHistograms", round(100 * (1 - totals[tool] / totals["baseline"]), 2))
    ax.set_xticks(range(len(bins)), [f"$2^{{{i}}}$" for i in range(5, 16)] + ["tuning"])
    ax.margins(x=0.02)
    ax.set_xlabel("Precision (number of bits)")
    ax.set_ylabel("Seconds spent")
    save(ax, path, "histogram_" + group, "Histogram for valid points" if group == "valid" else "Histogram for all the points")
