"""Plot and replay only verified capture and forecast packets from packets.json."""
import json
from io import BytesIO
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from PIL import Image

ROOT = Path(__file__).resolve().parent
capture = json.loads((ROOT / "packets.json").read_text())
rows = capture["rows"]
assert len(rows) == 17 and capture["inspection_matches_untouched"]
assert all(row["forecast"] == row["real_launch"] for row in rows)

BG = "#f7f8f4"
PANEL = "#ffffff"
INK = "#162b32"
MUTED = "#43595e"
LINE = "#dfe7e3"
REAL = "#a83f22"
FORECAST = "#215f82"
BEFORE = "#58716d"
CURSOR = "#cadad1"

beats = [row["beat_offset"] for row in rows]


def series(key, channel):
    return [row[key][channel] for row in rows]


def number_string(packet):
    return "  ".join(f"{value:3d}" for value in packet[:8])


def axes_at(figure, bounds, caption, channel, active, animate=False):
    panel = figure.add_axes(bounds, facecolor=PANEL)
    panel.set_axisbelow(True)
    panel.grid(axis="y", color=LINE, linewidth=0.9)
    panel.set_ylim(-7, 265)
    panel.set_xlim(-0.08, 4.08)
    panel.set_xticks(range(5))
    panel.set_yticks([0, 64, 128, 192, 255])
    panel.tick_params(axis="both", length=0, colors=MUTED, labelsize=8, pad=5)
    for spine in panel.spines.values():
        spine.set_color(LINE)
    panel.set_title(caption, loc="left", color=INK, fontweight="bold", pad=9, fontsize=11)
    panel.set_xlabel("Beat offset from the proposed launch", color=MUTED, labelpad=7, fontsize=8)
    panel.set_ylabel("DMX byte", color=MUTED, labelpad=6, fontsize=8)
    last = active + 1 if animate else len(rows)
    if animate:
        panel.axvspan(beats[active] - 0.04, beats[active] + 0.04, color=CURSOR, linewidth=0)
    panel.plot(beats[:last], series("without_launch", channel)[:last], linestyle=(0, (3, 3)),
               color=BEFORE, linewidth=1.7, label="Owner with no launch")
    panel.plot(beats[:last], series("real_launch", channel)[:last], color=REAL,
               linewidth=2.2, label="Real launch capture")
    panel.plot(beats[:last], series("forecast", channel)[:last], linestyle="none", marker="o",
               markerfacecolor=PANEL, markeredgewidth=1.4, markeredgecolor=FORECAST,
               markersize=4.7, label="Copied forecast")
    if animate:
        panel.plot(beats[active], rows[active]["forecast"][channel], marker="o", linestyle="none",
                   markeredgecolor=FORECAST, markerfacecolor=PANEL, markersize=8, markeredgewidth=1.7)
    return panel


def figure_for(index=None):
    animate = index is not None
    figure = plt.figure(figsize=(12.7, 7.2), facecolor=BG, dpi=116 if not animate else 86)
    figure.text(0.055, 0.918, "A cue forecast across one bar", fontsize=28,
                fontweight="bold", color=INK)
    figure.text(0.056, 0.865,
                "Synthetic two-fixture RGB rig  /  120 BPM virtual clock  /  DMX captured in memory",
                fontsize=10, color=MUTED)
    figure.text(0.945, 0.919, "17 / 17", ha="right", fontsize=21, fontweight="bold", color=FORECAST)
    figure.text(0.945, 0.875, "full packets matched", ha="right", color=MUTED, fontsize=9)
    left = axes_at(figure, [0.085, 0.411, 0.386, 0.326], "Running cue dimmer", 0, index, animate)
    axes_at(figure, [0.564, 0.411, 0.386, 0.326], "Proposed cue green", 6, index, animate)
    left.legend(loc="lower left", bbox_to_anchor=(-0.085, 1.115), ncols=3, fontsize=9,
                labelcolor=INK, frameon=False, borderaxespad=0, handlelength=2.2, columnspacing=1.9)
    figure.text(0.056, 0.281, "First eight bytes of universe 1", fontsize=11,
                fontweight="bold", color=INK)
    figure.text(0.056, 0.246, "Dimmer, red, green and blue for each fixture in patch order.",
                fontsize=8.6, color=MUTED)
    for x, label, color in [(0.060, "OWNER CLOCK", MUTED), (0.210, "NO LAUNCH", BEFORE),
                             (0.467, "FORECAST", FORECAST), (0.719, "REAL LAUNCH", REAL)]:
        figure.text(x, 0.199, label, fontsize=8, color=color, fontweight="bold")
    chosen = [rows[index]] if animate else [rows[i] for i in [0, 1, 16]]
    for row_index, row in enumerate(chosen):
        y = 0.161 - row_index * 0.035
        figure.text(0.060, y, f"{row['time_ms']:>5,} ms", fontsize=8.4, family="monospace", color=INK)
        for x, name in [(0.210, "without_launch"), (0.467, "forecast"), (0.719, "real_launch")]:
            figure.text(x, y, number_string(row[name]), fontsize=8.4, family="monospace", color=INK)
    if animate:
        figure.text(0.060, 0.111, f"Beat {beats[index]:.2f} of 4.00  /  captured tick {index + 1} of 17",
                    fontsize=8.5, color=FORECAST)
    figure.text(0.056, 0.036, "The inspected and untouched owners also matched on all 17 live model and packet samples.",
                fontsize=8.2, color=MUTED)
    figure.text(0.945, 0.036, f"Tolglow {capture['tolglow'][:12]}", ha="right", fontsize=8,
                family="monospace", color=MUTED)
    return figure


still = figure_for()
still.savefig(ROOT / "forecast-packet-comparison.png", facecolor=BG)
plt.close(still)

frames = []
for step in range(len(rows)):
    canvas = figure_for(step)
    with BytesIO() as buffer:
        canvas.savefig(buffer, format="png", facecolor=BG)
        buffer.seek(0)
        frames.append(Image.open(buffer).convert("RGB").quantize(colors=128))
    plt.close(canvas)
frames[0].save(ROOT / "forecast-packet-replay.gif", save_all=True, append_images=frames[1:],
               duration=[550] + [240] * 15 + [960], loop=0, optimize=True, disposal=2)
