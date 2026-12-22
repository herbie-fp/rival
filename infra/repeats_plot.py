import matplotlib.pyplot as plt
from matplotlib.ticker import PercentFormatter

from plot_common import TOOLS, bars, load_timeline, macro, save

timeline, path = load_timeline()
counts = {(tool, i): n for tool, i, n in timeline["instr-executed-cnt"] if i > 0}
plt.rcParams.update({"font.size": 12})
fig, ax = plt.subplots(figsize=(4, 3))
fig.tight_layout(pad=2.0)
totals = {}
for tool in TOOLS:
    full = {i: n for (name, i), n in counts.items() if name == tool + "-no-repeats" and n}
    actual = {i: counts.get((tool, i), 0) for i in full}
    totals[tool] = sum(actual.values())
    percentages = {i: 100 * actual[i] / n for i, n in full.items()}
    if tool == "rival-early-exit" and not full:
        continue
    offset = {"baseline": 0.9, "rival": 1.1, "rival-early-exit": 1.3}[tool]
    bars(ax, tool, [i + offset for i in range(len(full))], [percentages[i] for i in sorted(full)], 0.5)
    if full:
        suffix = "" if tool == "rival" else tool.title().replace("-", "")
        macro("AveragePercentageOfSkippedInstr" + suffix, round(100 * (1 - totals[tool] / sum(full.values())), 2))
        if tool == "rival":
            macro("MaximumPercentageOfSkippedInstr", round(100 - min(percentages.values()), 2))
if totals["baseline"]:
    macro("RivalInstrCountLessThanBaseline", round(100 * (1 - totals["rival"] / totals["baseline"]), 2))
ax.set_ylim(0, 100)
ax.yaxis.set_major_formatter(PercentFormatter())
ax.set_xlabel("Iteration")
ax.set_ylabel("Instructions executed")
save(ax, path, "repeats_plot", "Repeats plot")
