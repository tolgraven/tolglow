"""Render the recorded owner replay, its bounded curve and same-frame writes."""

import json
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.ticker import MultipleLocator

directory = Path(__file__).resolve().parent
data = json.loads((directory / "replay.json").read_text())
metrics = data["metrics"]
raw_frames = data["raw-replay"]["frames"]
compact_frames = data["compact-replay"]["frames"]
stroke = [row for row in data["raw-rows"] if row[1] <= 1625]
knots = [(index, value) for index, value in data["knots"] if index < len(stroke)]
regular_frames = [(raw, reduced) for raw, reduced in zip(raw_frames, compact_frames) if raw["time-ms"] <= 1625]
accent_frame = raw_frames[-1]
step_frame = next(frame for frame in raw_frames if any(key == "steps" for key, _ in frame["ordered-writes"]))
step_values = [value for key, value in step_frame["ordered-writes"] if key == "steps"]

ink = "#12253b"
muted = "#4d6175"
teal = "#008378"
purple = "#713d9b"
orange = "#ad4d24"
grid = "#dde5ed"
plt.rcParams.update({"font.family": "DejaVu Sans", "font.size": 10, "text.color": ink, "axes.labelcolor": muted})

fig = plt.figure(figsize=(12.8, 7.0), facecolor="#f7fafc")
layout = fig.add_gridspec(2, 2, width_ratios=[1.6, 1], height_ratios=[1.75, 1],
                          left=0.09, right=0.965, bottom=0.1, top=0.80, wspace=0.34, hspace=0.57)
level = fig.add_subplot(layout[0, 0])
error = fig.add_subplot(layout[1, 0], sharex=level)
accent = fig.add_subplot(layout[0, 1])
steps = fig.add_subplot(layout[1, 1])

fig.text(0.09, 0.938, "Recorded Push gesture", fontsize=25, fontweight="bold")
fig.text(0.09, 0.889, "Virtual Push 3 MIDI · Ember level · Accepted values from the live show owner",
         fontsize=11, color=muted)
fig.text(0.09, 0.852,
         f"{metrics['raw-rows']} recorded samples   ·   {metrics['knots']} stored values   ·   "
         f"{metrics['raw-bytes']:,} → {metrics['compact-bytes']:,} bytes   ·   "
         f"{metrics['committed-replay-error']:.4f} maximum value error",
         fontsize=10.5, color=teal, fontweight="bold")

for axes in (level, error, accent, steps):
    axes.set_facecolor("#ffffff")
    axes.grid(axis="y", color=grid, linewidth=0.8)
    axes.set_axisbelow(True)
    axes.spines[["top", "right", "left"]].set_visible(False)
    axes.spines["bottom"].set_color(grid)
    axes.tick_params(colors=muted, length=0, pad=6)

level.set_title("Continuous turn", loc="left", fontweight="bold", color=ink)
level.plot([frame["time-ms"] / 1000 for _, frame in regular_frames],
           [frame["level"] for _, frame in regular_frames], color=teal, linewidth=2.1, label="Bounded replay")
level.scatter([row[1] / 1000 for row in stroke], [row[2] for row in stroke],
              facecolors="none", edgecolors=purple, linewidths=1, s=20, label="Raw accepted values")
level.scatter([stroke[index][1] / 1000 for index, _ in knots],
              [value for _, value in knots], color=teal, marker="D", s=27, zorder=4, label="Stored knots")
level.set_ylabel("Ember level")
level.tick_params(labelbottom=False)
level.legend(loc="upper left", frameon=False, fontsize=9)

absolute = [abs(raw["level"] - bounded["level"]) for raw, bounded in regular_frames]
error.set_title("Absolute replay error", loc="left", fontweight="bold", color=ink)
error.plot([raw["time-ms"] / 1000 for raw, _ in regular_frames], absolute, color=teal, linewidth=1.45)
error.axhline(metrics["tolerance"], color=orange, linestyle="--", linewidth=1)
error.text(1.63, metrics["tolerance"] + 0.001, f"Tolerance {metrics['tolerance']:.3f}",
           color=orange, fontsize=8, ha="right")
error.set_ylim(0, metrics["tolerance"] * 1.3)
error.set_xlabel("Show time (seconds)")
error.set_ylabel("Level error")
error.set_xlim(0, 1.68)
error.xaxis.set_major_locator(MultipleLocator(0.4))
error.yaxis.set_major_locator(MultipleLocator(0.01))

accent.set_title(f"Accent and overwrite in one frame · {accent_frame['time-ms'] / 1000:.2f} s",
                 loc="left", fontweight="bold", color=ink)
accent_values = [value for key, value in accent_frame["ordered-writes"] if key == "level"]
accent.plot(range(3), accent_values, color="#becad6", linewidth=2)
accent.scatter([0, 1], accent_values[:2], color=purple, s=47, zorder=3, label="Recorded in gesture trace")
accent.scatter([2], accent_values[2:], color=orange, marker="D", s=44, zorder=3, label="Separate automation write")
for index, value in enumerate(accent_values):
    accent.annotate(f"{value:.2f}", (index, value), xytext=(0, 10), textcoords="offset points", ha="center",
                    fontsize=9, color=ink)
accent.set_xticks(range(3), ["Turn", "Accent lift", "Automation"])
accent.set_ylabel("Ember level")
accent.set_xlim(-0.3, 2.3)
accent.set_ylim(0.3, 0.91)
accent.legend(loc="lower left", frameon=False, fontsize=8.5)

steps.set_title(f"Integer steps in one frame · {step_frame['time-ms'] / 1000:.2f} s",
                loc="left", fontweight="bold", color=ink)
steps.step(range(len(step_values)), step_values, where="post", color=purple, linewidth=2)
steps.scatter(range(len(step_values)), step_values, color=purple, s=30, zorder=3)
steps.set_xticks(range(3), ["First", "Second", "Third"])
steps.set_yticks([2, 3, 7])
steps.set_ylabel("Integer value")
steps.set_xlim(-0.22, 2.22)
steps.set_ylim(0, 8)

fig.text(0.965, 0.023, "Positions and within-frame ordering are preserved in both replays.",
         ha="right", fontsize=9, color=muted)
fig.savefig(directory / "gesture-trace.png", dpi=155, facecolor=fig.get_facecolor())
