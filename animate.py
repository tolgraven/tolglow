"""Animate values and write order from the exact owner replay capture."""

import json
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from PIL import Image

directory = Path(__file__).resolve().parent
capture = json.loads((directory / "replay.json").read_text())
raw = capture["raw-replay"]["frames"]
bounded = capture["compact-replay"]["frames"]
regular = [(a, b) for a, b in zip(raw, bounded) if a["time-ms"] <= 1625]
steps_at = next(a["time-ms"] for a in raw if any(p == "steps" for p, _ in a["ordered-writes"]))
integers = [v for a in raw for p, v in a["ordered-writes"] if p == "steps"]
accent_at = raw[-1]["time-ms"]
accent_values = [v for p, v in raw[-1]["ordered-writes"] if p == "level"]
metrics = capture["metrics"]

ink = "#12253b"
muted = "#4d6175"
teal = "#008378"
purple = "#713d9b"
orange = "#ad4d24"
grid = "#dde5ed"
plt.rcParams.update({"font.family": "DejaVu Sans", "font.size": 9, "text.color": ink})

fig = plt.figure(figsize=(10, 5.5), dpi=96, facecolor="#f7fafc")
layout = fig.add_gridspec(2, 2, width_ratios=[1.65, 1], left=0.09, right=0.96,
                          top=0.79, bottom=0.13, wspace=0.33, hspace=0.53)
level = fig.add_subplot(layout[:, 0])
steps = fig.add_subplot(layout[0, 1])
accent = fig.add_subplot(layout[1, 1])

fig.text(0.09, 0.93, "Replaying a recorded Push gesture", fontsize=21, fontweight="bold")
fig.text(0.09, 0.875, "Virtual Push 3 MIDI · Actual accepted owner values from the Ember capture",
         fontsize=10, color=muted)
show_clock = fig.text(0.96, 0.83, "", fontsize=10, color=teal, ha="right", fontweight="bold")
footer = fig.text(0.96, 0.045, "", fontsize=8.5, color=muted, ha="right")

for axes in (level, steps, accent):
    axes.set_facecolor("#ffffff")
    axes.grid(axis="y", color=grid, linewidth=0.7)
    axes.set_axisbelow(True)
    axes.spines[["top", "right", "left"]].set_visible(False)
    axes.spines["bottom"].set_color(grid)
    axes.tick_params(colors=muted, length=0, pad=5)
    axes.yaxis.label.set_color(muted)

level.set_title("Continuous turn", loc="left", fontweight="bold")
level.set_xlabel("Show time (seconds)")
level.set_ylabel("Ember level")
level.set(xlim=(0, 1.68), ylim=(0.08, 0.73))
raw_line, = level.plot([], [], "o", markerfacecolor="none", color=purple, markersize=3.6, label="Raw accepted values")
bounded_line, = level.plot([], [], color=teal, linewidth=2.1, label="Bounded replay")
level.legend(loc="upper left", frameon=False)
level_marker = level.axvline(0, color=teal, linewidth=1, alpha=0.36)

steps.set_title(f"Integer writes · {steps_at / 1000:.2f} s", loc="left", fontweight="bold")
steps.set(xlim=(-0.3, 2.3), ylim=(0, 8))
steps.set_xticks(range(3), ["First", "Second", "Third"])
steps.set_yticks([2, 3, 7])
steps_line, = steps.step([], [], where="post", color=purple, marker="o", linewidth=1.7)

accent.set_title(f"Accent and overwrite · {accent_at / 1000:.2f} s", loc="left", fontweight="bold")
accent.set(xlim=(-0.3, 2.3), ylim=(0.3, 0.94))
accent.set_xticks(range(3), ["Turn", "Accent lift", "Automation"])
accent.set_yticks([0.42, 0.68, 0.80], ["0.42", "0.68", "0.80"])
accent_line, = accent.plot([], [], color="#b9c7d7", linewidth=1.8)
accent_dots = [accent.plot([i], [value], marker="D" if i == 2 else "o",
                          color=orange if i == 2 else purple, markersize=5, visible=False)[0]
               for i, value in enumerate(accent_values)]

frames = []
delays = []


def frame(cursor, step_count, accent_count, clock, delay):
    shown = regular[:cursor]
    raw_line.set_data([a["time-ms"] / 1000 for a, _ in shown], [a["level"] for a, _ in shown])
    bounded_line.set_data([b["time-ms"] / 1000 for _, b in shown], [b["level"] for _, b in shown])
    marker_time = shown[-1][0]["time-ms"] / 1000 if shown else 0
    level_marker.set_xdata([marker_time, marker_time])
    steps_line.set_data(range(step_count), integers[:step_count])
    accent_line.set_data(range(accent_count), accent_values[:accent_count])
    for index, dot in enumerate(accent_dots):
        dot.set_visible(index < accent_count)
    show_clock.set_text(f"Show time {clock / 1000:.2f} s")
    footer.set_text("Same-frame writes shown in commit order." if accent_count or step_count < 3 and step_count else
                    f"Maximum native error {metrics['committed-replay-error']:.4f} · "
                    f"Maximum dimmer error {metrics['dimmer-byte-error']}/255")
    fig.canvas.draw()
    frames.append(Image.frombytes("RGBA", fig.canvas.get_width_height(), bytes(fig.canvas.buffer_rgba())).convert("RGB"))
    delays.append(delay)


for cursor in range(1, len(regular) + 1, 2):
    t = regular[cursor - 1][0]["time-ms"]
    if cursor > 1 and regular[cursor - 3][0]["time-ms"] < steps_at <= t:
        for number_of_steps in (1, 2):
            frame(cursor, number_of_steps, 0, steps_at, 215)
    frame(cursor, 3 if t >= steps_at else 0, 0, t, 95)
frame(len(regular), 3, 0, 1650, 240)
for number_of_writes, duration in ((1, 460), (2, 460), (3, 1200)):
    frame(len(regular), 3, number_of_writes, accent_at, duration)
frames[0].save(directory / "gesture-replay.gif", save_all=True, append_images=frames[1:],
               optimize=True, duration=delays, loop=0)
