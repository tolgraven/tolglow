from pathlib import Path
import csv

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from PIL import Image

root = Path(__file__).parent
sample_rate = 48_000
frames_per_ms = sample_rate / 1000
warning_ms = 5


def read_trace(name):
    with (root / name).open(newline="") as stream:
        return [(int(row["frame"]), float(row["sample"])) for row in csv.DictReader(stream)]


traces = [
    read_trace("injected.csv"),
    read_trace("before-captured.csv"),
    read_trace("after-captured.csv"),
]
assert traces[0] == traces[1]
assert traces[2] == [(frame, 0.0) for frame in range(240, 480)]

background = "#fbfaf7"
ink = "#172326"
muted = "#506166"
grid = "#dde4e2"
warning_color = "#9b542b"
series_colors = ("#365a73", "#a0442a", "#11776e")

fig, axes = plt.subplots(3, 1, sharex=True, figsize=(9.6, 5.25), dpi=112)
fig.patch.set_facecolor(background)
fig.subplots_adjust(left=.118, right=.965, top=.762, bottom=.131, hspace=.74)
fig.text(.118, .942, "PCM across a possible overflow", fontsize=24, weight="bold", color=ink)
fig.text(.118, .886, "The same injected capture at 48 kHz on both revisions", fontsize=11, color=muted)
fig.text(.118, .829, "Normalized PCM", fontsize=9, weight="bold", color=muted)
fig.text(
    (fig.subplotpars.left + fig.subplotpars.right) / 2,
    .829, "Possible overflow warning", ha="center",
    color=warning_color, fontsize=9, weight="bold",
)
fig.text(.965, .031, "Time from capture start (ms)", color=muted, fontsize=9, ha="right")

panel_text = [
    ("Injected reads", "240 prefix frames, then 240 silent frames"),
    ("Before · actual capture buffer", "480 frames published"),
    ("After · actual capture buffer", "240 frames published"),
]

lines = []
for ax, (title, subtitle), color in zip(axes, panel_text, series_colors, strict=True):
    ax.set_facecolor("#ffffff")
    ax.set_xlim(0, 10)
    ax.set_ylim(-.115, .72)
    ax.set_yticks([0, .55], labels=["0", "0.55"])
    ax.set_xticks(range(11))
    ax.tick_params(axis="both", colors=muted, length=0, pad=5, labelsize=8)
    ax.grid(which="major", color=grid, linewidth=.55)
    for spine in ax.spines.values():
        spine.set_visible(False)
    ax.axvline(warning_ms, linestyle=(0, (3, 3)), linewidth=1.2, color=warning_color)
    ax.text(0, 1.16, title, transform=ax.transAxes, ha="left", fontsize=11,
            weight="bold", color=ink, va="baseline")
    ax.text(1, 1.16, subtitle, transform=ax.transAxes, ha="right", fontsize=9,
            color=muted, va="baseline")
    line, = ax.plot([], [], color=color, linewidth=2.35, drawstyle="steps-post")
    lines.append(line)

axes[2].axvspan(0, warning_ms, color="#ecede8", zorder=0)
discarded = axes[2].text(2.5, .28, "Prefix discarded", color=muted, fontsize=9,
                        ha="center", va="center", visible=True)


def show_trace(index, fraction):
    samples = traces[index]
    count = round(len(samples) * fraction)
    if count <= 0:
        lines[index].set_data([], [])
        return
    selected = samples[:count]
    times = [frame / frames_per_ms for frame, _ in selected]
    values = [sample for _, sample in selected]
    times.append((selected[-1][0] + 1) / frames_per_ms)
    values.append(selected[-1][1])
    lines[index].set_data(times, values)


for index in range(len(traces)):
    show_trace(index, 1)
fig.savefig(root / "pcm-overflow.png", facecolor=background)

frames = []
holds = []
for step in range(39):
    for index, (start, end) in enumerate(((0, 9), (12, 21), (24, 34))):
        show_trace(index, max(0, min(1, (step - start) / (end - start))))
    discarded.set_visible(step >= 24)
    fig.canvas.draw()
    width, height = fig.canvas.get_width_height()
    rgba = Image.frombytes("RGBA", (width, height), bytes(fig.canvas.buffer_rgba()))
    frames.append(rgba.convert("RGB").quantize(colors=128, method=Image.Quantize.MEDIANCUT))
    holds.append(125 if step < 38 else 1250)

frames[0].save(
    root / "pcm-overflow.gif",
    save_all=True,
    append_images=frames[1:],
    duration=holds,
    loop=0,
    optimize=True,
)
