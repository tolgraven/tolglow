"""Plot the captured owner samples and the live cue lifetimes."""
import csv
import sys
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.ticker import MultipleLocator, PercentFormatter

root = Path(sys.argv[1])
with (root / "frames.csv").open(newline="") as file:
    rows = list(csv.DictReader(file))
times = [float(row["time_ms"]) / 1000 for row in rows]
stop_index = next(index for index in range(1, len(rows))
                  if rows[index - 1]["player_ramp"] == "true" and rows[index]["player_ramp"] == "false")
stop = times[stop_index]
held_haze = float(rows[stop_index]["haze_level"])
figure, (levels, lifetimes) = plt.subplots(2, 1, figsize=(10.4, 5.2), sharex=True,
                                         gridspec_kw={"height_ratios": [3, 1], "hspace": 0.17})
figure.patch.set_facecolor("#f4f6f7")
ink, teal, amber = "#203038", "#005b65", "#9e410b"
figure.text(0.225, 0.93, "Stopping the showcase player preserves operator work", color=ink,
            fontsize=17, weight="bold")
figure.text(0.225, 0.878, "Committed 40 Hz samples from a capture-only show", color="#4b6068", fontsize=10)
for axis in (levels, lifetimes):
    axis.set_facecolor("#f4f6f7")
    axis.axvline(stop, color="#454f55", linewidth=1.3, linestyle=(0, (4, 3)), zorder=1)
    axis.spines[["top", "right", "left"]].set_visible(False)
    axis.spines["bottom"].set_color("#b8c4c9")
    axis.tick_params(colors=ink, length=0, pad=7)

levels.plot(times, [float(row["wash_level"]) for row in rows], color=teal, linewidth=2.5,
            label="Wash tide · operator ramp")
levels.plot(times, [float(row["haze_level"]) for row in rows], color=amber, linewidth=2.5,
            label="Haze · showcase ramp")
levels.scatter([stop], [held_haze], s=35, color=amber, zorder=5)
levels.annotate(f"Showcase stops at {stop:.3f} s", (stop, 0.94), xytext=(12, 0), textcoords="offset points",
                color=ink, fontsize=10, ha="left", va="center")
levels.text(times[-1], held_haze + 0.04, f"Holds {held_haze:.0%}", color=amber, fontsize=10, ha="right")
levels.legend(loc="lower right", bbox_to_anchor=(1, 1.01), frameon=False, labelcolor=ink, fontsize=10)
levels.set_ylabel("Committed level", color=ink, fontsize=10)
levels.set_ylim(0, 1)
levels.set_yticks([0, 0.25, 0.5, 0.75, 1])
levels.yaxis.set_major_formatter(PercentFormatter(1))
levels.grid(axis="y", color="#d6dfe2", linewidth=0.75)
for index, key, color in ((1, "operator_macro", teal), (0, "player_beams", amber)):
    active = [(start, (stop_time - start)) for start, stop_time, row in zip(times, times[1:], rows)
              if row[key] == "true"]
    lifetimes.broken_barh(active, (index - 0.16, 0.32), facecolors=color, edgecolors="none")
lifetimes.set_yticks([1, 0], ["Operator · Mixed movement", "Showcase · Beam shafts"])
lifetimes.set_ylim(-0.42, 1.42)
lifetimes.set_xlim(0, times[-1])
lifetimes.xaxis.set_major_locator(MultipleLocator(0.5))
lifetimes.set_xlabel("Show time (seconds)", color=ink, fontsize=10)
figure.subplots_adjust(left=0.225, right=0.96, top=0.81, bottom=0.14)
figure.savefig(root / "showcase-stop-capture.png", dpi=155, facecolor=figure.get_facecolor())
