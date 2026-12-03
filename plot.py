"""Draw the sink-captured target bytes over the first 1.2 seconds."""
import csv
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt


directory = Path(__file__).parent
with (directory / "packet-trace.csv").open() as stream:
    data = list(csv.DictReader(stream))

times = [int(row["time_ms"]) for row in data]
alias_values = [int(row["fast-unknown-off"]) for row in data]
alias_rises = [time for time, before, after in zip(times, [0] + alias_values, alias_values)
               if before <= 127 < after]
alias_rate = max(sum(time - 1000 < edge <= time for edge in alias_rises) for time in alias_rises)
colors = {"original": "#324b70", "delivered": "#ad3e1e", "grid": "#d8dfe6"}
plt.rcParams.update({"font.family": "DejaVu Sans", "font.size": 10})
fig, (small, large, alias) = plt.subplots(3, 1, figsize=(10.8, 6.8), sharex=True)
fig.subplots_adjust(left=0.09, right=0.965, top=0.83, bottom=0.13, hspace=0.62)
fig.text(0.09, 0.95, "Strobe-to-dimmer translation on two target areas",
         size=19, weight="bold", color="#16283a")
fig.text(0.09, 0.899, "Regular shutter endpoint: 10 Hz  ·  In-memory DMX at 40 owner ticks/s",
         size=11, color="#44596c")

for axis, size, title in [
    (small, "small", "One RGB wash · 12.5% modeled capacity"),
    (large, "large", "Seven RGB washes · 87.5% modeled capacity"),
]:
    off = [int(row[f"{size}-off"]) for row in data]
    on = [int(row[f"{size}-on"]) for row in data]
    axis.step(times, off, where="post", color=colors["original"], linewidth=1.2, label="Guard off")
    axis.step(times, on, where="post", color=colors["delivered"], linewidth=1.6,
              linestyle="--" if size == "small" else "-", label="Guard on")
    axis.set_title(title, loc="left", weight="bold", size=11, pad=10)
    axis.set_ylim(-12, 269)
    axis.set_yticks([0, 127, 255])
    axis.set_ylabel("Red byte")
    axis.grid(axis="y", color=colors["grid"], linewidth=0.8)
    axis.spines[["right", "top"]].set_visible(False)

small.legend(loc="upper right", bbox_to_anchor=(1.0, 1.4), ncol=2, frameon=False)
alias.step(times, alias_values, where="post",
           color="#644b80", linewidth=1.6)
alias.set_title(f"30 Hz request at 40 frames/s · guard off · aliases to {alias_rate} bright rises/s", loc="left",
                weight="bold", size=11, pad=10)
alias.set_ylim(-12, 269)
alias.set_yticks([0, 127, 255])
alias.set_ylabel("Red byte")
alias.grid(axis="y", color=colors["grid"], linewidth=0.8)
alias.spines[["right", "top"]].set_visible(False)
alias.set_xlabel("Owner time (ms)")
alias.set_xlim(-2, 1200)
fig.text(0.09, 0.044, "The guard preserved 10 bright rises/s on one wash and held the seven-wash cue to 3 bright rises/s.",
         size=9.5, color="#44596c")
fig.savefig(directory / "translated-strobe.png", dpi=160, facecolor="white")
