from pathlib import Path
from statistics import median
import re

import matplotlib.pyplot as plt

root = Path(__file__).parent
series = {}
for line in (root / "replay.log").read_text().splitlines():
    match = re.match(r"^\{:(tick|admission) \[", line)
    if not match:
        continue
    rows = re.findall(r":(stock|candidate) \{:cpu-ns \d+, :allocated-bytes (\d+)\}", line)
    pairs = [dict((arm, int(num)) for arm, num in rows[i:i + 2])
             for i in range(0, len(rows), 2)]
    assert len(pairs) == 120 and all(len(pair) == 2 for pair in pairs)
    series[match.group(1)] = [(pair["stock"] - pair["candidate"]) / 1024 for pair in pairs]

fig, ax = plt.subplots(figsize=(10, 4.6), layout="constrained")
for key, label, y, color in (
    ("tick", "Grid tick", 1, "#0f766e"),
    ("admission", "Complete grid admission", 0, "#4f46a8"),
):
    values = series[key]
    mid = median(values)
    ax.hlines(y, min(values), max(values), color=color, linewidth=5, alpha=.45)
    ax.scatter(mid, y, color=color, s=130, zorder=3, edgecolors="white")
    ax.annotate(f"{mid:.1f} KiB median", (mid, y), xytext=(0, 14),
                textcoords="offset points", ha="center", color=color,
                fontsize=11, weight="bold")

ax.set_xlim(111, 122)
ax.set_ylim(-.55, 1.62)
ax.set_yticks([0, 1], ["Complete grid admission", "Grid tick"])
ax.set_xlabel("Owner-thread allocation saved per 64-launch beat (KiB)", labelpad=13)
ax.set_title("Allocation fell in every paired grid replay", loc="left", pad=24, weight="bold", fontsize=17)
ax.text(0, 1.04, "Capture-only Linux replay · 120 pairs per scope · line shows min–max",
        transform=ax.transAxes, color="#475569", fontsize=10)
ax.spines[["top", "right", "left"]].set_visible(False)
ax.spines["bottom"].set_color("#a3afbf")
ax.tick_params(axis="y", length=0, pad=10)
ax.grid(axis="x", alpha=.2)
ax.set_axisbelow(True)
fig.savefig(root / "grid-receipt-allocation.png", dpi=160, facecolor="white")
