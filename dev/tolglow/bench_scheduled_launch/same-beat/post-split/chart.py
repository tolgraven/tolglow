import csv
from pathlib import Path
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.ticker import MaxNLocator

root = Path(__file__).resolve().parent
with (root / "comparison.tsv").open() as stream:
    data = {(row["arm"], row["metric"]): float(row["p50"]) for row in csv.DictReader(stream, delimiter="\t")}
fig, axes = plt.subplots(1, 2, figsize=(8.5, 2.8), layout="constrained")
for ax, (measure, title, unit, scale) in zip(axes, [
    ("resolve-64-cpu-ns", "Caller CPU", "ms per request", 1),
    ("resolve-64-bytes", "Allocation", "MB per request", 1e6),
]):
    vals = [data[(arm, measure)] / scale for arm in ("before", "after")]
    ax.barh([1, 0], vals, color=["#6f7780", "#156d62"], height=.55)
    ax.set_yticks([1, 0], ["Before", "With reuse"])
    ax.set_title(title, loc="left")
    ax.set_xlabel(unit)
    ax.xaxis.set_major_locator(MaxNLocator(4))
    ax.set_xlim(0, 1.28*max(vals))
    for y, value in zip([1, 0], vals):
        ax.text(value+max(vals)*0.025, y, f"{value:.2f}", va="center", fontsize=10)
    ax.spines[["top", "right", "left"]].set_visible(False)
    ax.tick_params(axis="y", length=0)
fig.suptitle("Resolving 64 distinct scheduled cue IDs · median of 160 calls", x=.01, ha="left", fontsize=14)
fig.savefig(root / "resolve-cue-ids.png", dpi=150)
