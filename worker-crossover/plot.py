"""Render the two 40 ms-gap crossover runs. Requires matplotlib."""
from pathlib import Path
import json
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D

root = Path(__file__).resolve().parent
colors = {"fresh": "#14624e", "reused": "#8553a1"}
fig, panels = plt.subplots(1, 2, figsize=(9, 4.5), sharey=True)
for p, name in zip(panels, ("short-1", "short-2")):
    data = [json.loads(line) for line in (root / f"{name}.jsonl").read_text().splitlines()][1:-1]
    for position, color in colors.items():
        series = sorted(row["handoff-to-ready-ns"] / 1e6 for row in data if row["position"] == position)
        p.step(series, [(i + 1) * 100 / len(series) for i in range(len(series))], where="post",
               color=color, linewidth=2)
    p.set_title(f"JVM {name[-1]}", loc="left", fontsize=13)
    p.set_xlim(0, 25)
    p.set_ylim(0, 102)
    p.set_xlabel("Time until all six results were ready (ms)", fontsize=10)
    p.grid(axis="y", color="#d3d9d6", linewidth=.6)
    p.spines[["top", "right"]].set_visible(False)
panels[0].set_ylabel("Completed batches (%)")
fig.suptitle("Audio analysis batches finished late on both worker positions",
             x=.07, y=.98, ha="left", fontsize=15, weight="bold")
fig.legend([Line2D([], [], color=c, linewidth=2) for c in colors.values()],
           ["First submission to worker", "Second submission to worker"],
           loc="upper left", bbox_to_anchor=(.06,.915), ncol=2, frameon=False)
fig.subplots_adjust(left=.075, right=.98, top=.75, bottom=.2, wspace=.13)
fig.text(.07, .035, "Shared Linux host · 64 batches per position per JVM · 70 and 180 BPM · 40 ms idle before submission", fontsize=9)
fig.savefig(root / "worker-readiness.png", dpi=145)
