#!/usr/bin/env python3
"""Plot the captured DMX bytes and replay the sampled timeline."""
import csv
import sys
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.animation import FuncAnimation, PillowWriter

root = Path(sys.argv[1])
with (root / "fidelity-trace.csv").open(newline="") as stream:
    rows = list(csv.DictReader(stream))
times = [int(row["time_ms"]) for row in rows]


def series(name):
    return [int(row[name]) for row in rows]


fig, axes = plt.subplots(3, 1, sharex=True, figsize=(9.5, 6.4), layout="constrained")
fig.suptitle("XR8 strobe substitution · Captured owner packets", x=0.02, ha="left", weight="bold")

axes[0].step(times, series("modulated-source_strobe"), where="post", color="#8153A3", marker="o")
axes[0].set_title("Shutter attack · Translation refused", loc="left", weight="bold")
axes[0].set_ylim(-1, 13)
axes[0].set_yticks([0, 5, 11])

axes[1].step(times, series("authored-envelope_dimmer"), where="post", label="Source", color="#718098", marker="o")
axes[1].step(times, series("translated-envelope_dimmer"), where="post", label="Destination", color="#1F7491", linestyle="--")
axes[1].set_title("Authored dimmer attack · Preserved during the pulse high", loc="left", weight="bold")
axes[1].set_ylim(-10, 172)
axes[1].set_yticks([0, 77, 153])

axes[2].step(times, series("hdr-source_green"), where="post", label="Source", color="#718098", marker="o")
axes[2].step(times, series("hdr-target_green"), where="post", label="Destination", color="#147960", linestyle="--")
axes[2].set_title("HDR highlight · Green byte from overdrive", loc="left", weight="bold")
axes[2].set_ylim(-5, 75)
axes[2].set_yticks([0, 32, 64])
axes[2].set_xlabel("Milliseconds since launch")

for i, axis in enumerate(axes):
    axis.set_ylabel("DMX byte")
    axis.set_xticks([0, 200, 500, 750, 1000])
    axis.grid(color="#E6EAF0")
    axis.spines[["top", "right"]].set_visible(False)
    if i:
        axis.legend(loc="lower right", ncol=2, frameon=False)
fig.savefig(root / "strobe-fidelity.png", dpi=125)

cursors = [axis.axvline(0, color="#BF6935", alpha=.8) for axis in axes]


def move_cursor(time):
    for cursor in cursors:
        cursor.set_xdata([time, time])
    return cursors


frames = list(range(0, 1001, 50)) + [1000] * 8
animation = FuncAnimation(fig, move_cursor, frames=frames, blit=True)
animation.save(root / "strobe-fidelity.gif", writer=PillowWriter(fps=10), dpi=80)
