"""Render the two original-predicate schedules from the actual replay output."""
from pathlib import Path
import re
import sys

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch

trace_path = Path(sys.argv[1])
output_path = Path(sys.argv[2])
schedules = {"early-exact": [], "late-exact": []}
for line in trace_path.read_text().splitlines():
    schedule = re.search(r":schedule :([a-z-]+)", line)
    if schedule and schedule[1] in schedules:
        schedules[schedule[1]].append(line)

plt.rcParams["font.family"] = "DejaVu Sans"
fig, ax = plt.subplots(figsize=(11, 5.3), dpi=135)
fig.subplots_adjust(left=0, right=1, bottom=0, top=1)
fig.patch.set_facecolor("#f6f7fa")
ax.set_xlim(0, 1100)
ax.set_ylim(0, 530)
ax.axis("off")

ink = "#15223b"
muted = "#465675"
spectator = "#526786"
query = "#08695d"
timeout = "#a54328"
rule = "#d6deea"
def label(x, y, value, *, size=11, color=ink, weight="normal", align="left"):
    ax.text(x, y, value, fontsize=size, color=color, weight=weight, ha=align, va="center")

label(44, 492, "When the ten-query update arrives", size=22, weight="bold")
label(44, 457, "Java 21 replay over Jetty WebSockets with all eight samplers blocked", size=12, color=muted)
frame_x = {5: 350, 6: 530, 7: 710, 8: 890}

for schedule, bottom in [("early-exact", 246), ("late-exact", 60)]:
    lines = schedules[schedule]
    dropped = [line for line in lines if ":event :drop-request" in line]
    kept = [line for line in lines if all(fragment in line for fragment in
                  (":count 10,", ":client :queries", ":sample-frames {}", ":event :packet-applied"))]
    fresh = [line for line in lines if ":event :fresh-after-release" in line]
    assert len(kept) == len(dropped) == len(fresh) == 1
    assert ":sample-frames {8 10}" in fresh[0]
    kept_frame = int(re.search(r":frame (\d+)", kept[0])[1])
    spectator_frames = [int(re.search(r":frame (\d+)", line)[1])
                        for line in lines if ":event :packet-applied" in line and ":client :spectator" in line]
    assert spectator_frames[-4:] == [5, 6, 7, 8]

    early = schedule == "early-exact"
    assert kept_frame == (5 if early else 8)
    expected = ":original-predicate-timed-out" if early else ":original-predicate-matched"
    assert any(expected in line for line in lines)
    ax.add_patch(FancyBboxPatch((42, bottom), 1016, 160, boxstyle="round,pad=0,rounding_size=12",
                                facecolor="white", edgecolor=rule, linewidth=1))
    label(67, bottom + 132, f"Removal processed at frame {kept_frame}", size=14, weight="bold")
    label(67, bottom + 80, "Full-state spectator", color=muted)
    label(67, bottom + 38, "Query-only reader", color=muted)

    ax.hlines(bottom + 80, frame_x[5], frame_x[8], color=rule, linewidth=2)
    for frame in spectator_frames[-4:]:
        x = frame_x[frame]
        ax.scatter(x, bottom + 80, s=48, c=spectator, zorder=4)
        label(x, bottom + 103, str(frame), size=10, color=muted, align="center")

    x = frame_x[kept_frame]
    ax.scatter(x, bottom + 38, s=69, c=query, marker="D", zorder=4)
    if early:
        ax.hlines(bottom + 38, x + 12, frame_x[8] - 12, color=rule, linewidth=1.5, linestyles="dashed")
        label(x + 14, bottom + 19, "Ten kept queries ACKed", size=10, color=query)
        ax.scatter(frame_x[8], bottom + 38, s=57, c=timeout, marker="x", linewidths=1.7, zorder=4)
        label(frame_x[8] + 14, bottom + 38, "No packet", size=11, color=timeout)
    else:
        label(x - 15, bottom + 38, "Ten kept queries", size=11, color=query, align="right")
    label(1034, bottom + 132, "Original wait timed out" if early else "Original wait matched",
          size=11, color=timeout if early else query, weight="bold", align="right")

label(44, 25, "After release in both runs, all ten kept queries reported fresh results from frame 8.",
      size=11, color=muted)
fig.savefig(output_path, dpi=135)
