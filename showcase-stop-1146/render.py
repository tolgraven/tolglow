"""Plot the captured owner samples and the live cue lifetimes."""
import csv
import sys
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Rectangle
from matplotlib.ticker import MultipleLocator, PercentFormatter
from PIL import Image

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
stop_markers = []
for axis in (levels, lifetimes):
    axis.set_facecolor("#f4f6f7")
    stop_markers.append(axis.axvline(stop, color="#454f55", linewidth=1.3, linestyle=(0, (4, 3)), zorder=1))
    axis.spines[["top", "right", "left"]].set_visible(False)
    axis.spines["bottom"].set_color("#b8c4c9")
    axis.tick_params(colors=ink, length=0, pad=7)

wash_levels = [float(row["wash_level"]) for row in rows]
haze_levels = [float(row["haze_level"]) for row in rows]
wash_line, = levels.plot(times, wash_levels, color=teal, linewidth=2.5,
                         label="Wash tide · operator ramp")
haze_line, = levels.plot(times, haze_levels, color=amber, linewidth=2.5,
                         label="Haze · showcase ramp")
stop_markers.extend([
    levels.scatter([stop], [held_haze], s=35, color=amber, zorder=5),
    levels.annotate(f"Showcase stops at {stop:.3f} s", (stop, 0.94), xytext=(12, 0),
                    textcoords="offset points", color=ink, fontsize=10, ha="left", va="center"),
    levels.text(times[-1], held_haze + 0.04, f"Holds {held_haze:.0%}", color=amber, fontsize=10, ha="right"),
])
levels.legend(loc="lower right", bbox_to_anchor=(1, 1.01), frameon=False, labelcolor=ink, fontsize=10)
levels.set_ylabel("Committed level", color=ink, fontsize=10)
levels.set_ylim(0, 1)
levels.set_yticks([0, 0.25, 0.5, 0.75, 1])
levels.yaxis.set_major_formatter(PercentFormatter(1))
levels.grid(axis="y", color="#d6dfe2", linewidth=0.75)
segments = []
for index, key, color in ((1, "operator_macro", teal), (0, "player_beams", amber)):
    start = None
    for time, row in zip(times, rows):
        if row[key] == "true" and start is None:
            start = time
        if row[key] == "false" and start is not None:
            segments.append((lifetimes.add_patch(Rectangle((start, index - 0.16), time - start, 0.32,
                                                            facecolor=color, edgecolor="none")), start, time))
            start = None
    if start is not None:
        segments.append((lifetimes.add_patch(Rectangle((start, index - 0.16), times[-1] - start, 0.32,
                                                        facecolor=color, edgecolor="none")), start, times[-1]))
lifetimes.set_yticks([1, 0], ["Operator · Mixed movement", "Showcase · Beam shafts"])
lifetimes.set_ylim(-0.42, 1.42)
lifetimes.set_xlim(0, times[-1])
lifetimes.xaxis.set_major_locator(MultipleLocator(0.5))
lifetimes.set_xlabel("Show time (seconds)", color=ink, fontsize=10)
figure.subplots_adjust(left=0.225, right=0.96, top=0.81, bottom=0.14)
figure.savefig(root / "showcase-stop-capture.png", dpi=155, facecolor=figure.get_facecolor())

figure.set_dpi(105)
frames = []
indices = sorted(set(range(0, len(rows), 2)) | {stop_index, len(rows) - 1})
for index in indices:
    time = times[index]
    wash_line.set_data(times[:index + 1], wash_levels[:index + 1])
    haze_line.set_data(times[:index + 1], haze_levels[:index + 1])
    for marker in stop_markers:
        marker.set_visible(index >= stop_index)
    for bar, start, end in segments:
        bar.set_width(max(0, min(time, end) - start))
    figure.canvas.draw()
    frame = Image.frombytes("RGBA", figure.canvas.get_width_height(), figure.canvas.buffer_rgba().tobytes())
    frames.append(frame.convert("RGB"))

durations = [round((times[second] - times[first]) * 1000) for first, second in zip(indices, indices[1:])]
frames[0].save(root / "showcase-stop-capture.gif", save_all=True, append_images=frames[1:],
               duration=durations + [1250], loop=0, optimize=True)
