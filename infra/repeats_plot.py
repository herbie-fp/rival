import matplotlib.pyplot as plt
from matplotlib.ticker import MaxNLocator, PercentFormatter

from plot_common import TOOLS, bars, load_timeline, save

timeline, path = load_timeline()
counts = {(tool, i): n for tool, i, n in timeline["instr-executed-cnt"] if i > 0}
plt.rcParams.update({"font.size": 12})
fig, ax = plt.subplots(figsize=(4, 3))
fig.tight_layout(pad=2.0)
last_iteration = 0
for tool in TOOLS:
    full = {i: n for (name, i), n in counts.items() if name == tool + "-no-repeats" and n}
    actual = {i: counts.get((tool, i), 0) for i in full}
    percentages = {i: 100 * actual[i] / n for i, n in full.items()}
    iterations = sorted(percentages)
    last_iteration = max(last_iteration, max(iterations, default=0))
    bars(ax, tool, iterations, [percentages[i] for i in iterations])
if last_iteration:
    ax.set_xlim(0.5, last_iteration + 0.5)
ax.xaxis.set_major_locator(MaxNLocator(integer=True))
ax.set_ylim(0, 100)
ax.yaxis.set_major_formatter(PercentFormatter())
ax.set_xlabel("Iteration")
ax.set_ylabel("Instructions executed")
save(ax, path, "repeats_plot", "Repeats plot")
