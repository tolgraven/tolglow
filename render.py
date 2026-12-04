"""Plot the verified ArtDMX bytes from the exact baseline and candidate."""
import io
import sys
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from PIL import Image

from verify import verify


PAPER = "#f3f5f4"
WHITE = "#ffffff"
INK = "#202c31"
MUTED = "#43585f"
GRID = "#dce5e4"
BASELINE = "#9c5534"
CANDIDATE = "#146d67"
REFUSAL = "#993a4b"

plt.rcParams.update({"font.family": "DejaVu Sans", "text.color": INK, "axes.labelcolor": MUTED,
                     "xtick.color": MUTED, "ytick.color": MUTED})


def draw_trace(ax, case, progress, color, dashed=False):
    rows = [r for r in case["records"] if r["beat"] <= progress]
    if rows:
        ax.step([r["beat"] for r in rows], [r["channel-1"] for r in rows], where="post",
                linewidth=2.9 if dashed else 2.0, linestyle="--" if dashed else "-",
                color=color, zorder=4 if dashed else 3)
    measured = [r for r in rows if r["new-packets"]]
    ax.scatter([r["beat"] for r in measured], [r["channel-1"] for r in measured],
               s=11, color=color, linewidths=0, zorder=5)


def render(summary, baseline, candidate, progress, *, final=False):
    fig = plt.figure(figsize=(10.9, 6.1), dpi=110, facecolor=PAPER)
    fig.text(.072, .941, "A linked knob follows the retarget limit", fontsize=23, weight="semibold")
    fig.text(.072, .885, "Two agents turn the same linked dimmer. The third turn comes before the next bar.",
             fontsize=11.2, color=MUTED)
    ax = fig.add_axes([.074, .216, .882, .53])
    ax.set(xlim=(-.07, 5.5), ylim=(-8, 270), xticks=range(6), yticks=[0, 64, 128, 192, 255])
    ax.set_xlabel("Transport beat", fontsize=10.5, labelpad=8)
    ax.set_ylabel("DMX byte", fontsize=10.5, labelpad=8)
    ax.set_facecolor(WHITE)
    ax.set_axisbelow(True)
    ax.grid(axis="y", color=GRID, linewidth=.8)
    for spine in ax.spines.values():
        spine.set_visible(False)
    ax.tick_params(axis="both", length=0, labelsize=10, pad=5)

    cand_turns = summary["candidate"]["turns"]
    third = cand_turns["third-turn"]
    next_bar = cand_turns["next-bar-turn"]["beat"]
    ax.axvspan(third["beat"], next_bar, color="#f7f0eb", linewidth=0, zorder=0)
    for beat, label in ((third["beat"], "Third turn in bar 1"), (next_bar, "Bar 2 opens")):
        ax.axvline(beat, color="#788787", linestyle=(0, (4, 3)), linewidth=.9, alpha=.8, zorder=2)
        ax.text(beat, 278, label, fontsize=10, color=MUTED, ha="center", va="bottom", clip_on=False)

    draw_trace(ax, candidate, progress, CANDIDATE)
    draw_trace(ax, baseline, progress, BASELINE, dashed=True)
    if progress >= third["beat"]:
        ax.scatter([third["beat"]], [third["channel-1"]], marker="X", s=117, c=REFUSAL,
                   linewidth=.9, edgecolors=WHITE, zorder=8)

    before_bar_base = summary["baseline"]["channel-1-third-turn-through-end-of-bar"][-1]
    before_bar_cand = summary["candidate"]["channel-1-third-turn-through-end-of-bar"][-1]
    final_byte = summary["candidate"]["channel-1-next-bar"][-1]
    if progress >= 2.6:
        ax.text(2.45, before_bar_base + 8, f"Third turn accepted · reached {before_bar_base}",
                fontsize=10.5, color=BASELINE)
        ax.text(2.45, before_bar_cand + 8, f"Third turn refused · continued to {before_bar_cand}",
                fontsize=10.5, color=CANDIDATE)

    if progress >= 5.0:
        ax.annotate(f"Both reach {final_byte}", xy=(5.25, final_byte), xytext=(5.32, final_byte + 31),
                    color=MUTED, ha="right", va="center", fontsize=10.5,
                    arrowprops={"arrowstyle": "-", "shrinkA": 2, "shrinkB": 4, "color": MUTED, "linewidth": .8})

    legend = [Line2D([0], [0], color=BASELINE, linestyle="--", linewidth=2.4, marker="o",
                     markersize=3, label="Before fix"),
              Line2D([0], [0], color=CANDIDATE, linewidth=2.1, marker="o", markersize=3, label="After fix"),
              Line2D([0], [0], linestyle="", marker="X", color=REFUSAL, markersize=7, label="Rate-limit refusal")]
    fig.legend(handles=legend, loc="upper left", bbox_to_anchor=(.067, .854), frameon=False,
               ncol=3, fontsize=10, handlelength=1.6, columnspacing=1.6)
    fig.text(.074, .096, "Encoded ArtDMX · In-memory sink · Universe 1, channel 1 · 120 BPM, 4/4",
             fontsize=10, color=MUTED)
    fig.text(.074, .063,
             f"Tolglow {summary['baseline']['tolglow'][:10]} → {summary['candidate']['tolglow'][:10]}"
             f"   /   Afterglow {summary['afterglow'][:10]}",
             fontsize=8.8, color=MUTED, family="DejaVu Sans Mono")
    if not final:
        fig.text(.953, .065, f"Beat {progress:.2f}", fontsize=9, color=MUTED,
                 ha="right", family="DejaVu Sans Mono")

    buffer = io.BytesIO()
    fig.savefig(buffer, format="png", dpi=fig.dpi)
    plt.close(fig)
    buffer.seek(0)
    return buffer


def main(base_file, cand_file, output):
    summary, baseline, candidate = verify(base_file, cand_file)
    output.mkdir(parents=True, exist_ok=True)
    end = candidate["records"][-1]["beat"]
    with render(summary, baseline, candidate, end, final=True) as img:
        (output / "linked-knob-retarget.png").write_bytes(img.getvalue())
    turns = {r["beat"] for r in summary["candidate"]["turns"].values()}
    beats = sorted({r["beat"] for r in candidate["records"][::2]} | turns | {end})
    frames, durations = [], []
    for beat in beats:
        with render(summary, baseline, candidate, beat) as img:
            frames.append(Image.open(img).convert("P", palette=Image.Palette.ADAPTIVE, colors=96))
        durations.append(225 if beat in turns else 105)
    durations[-1] = 1200
    gif_path = output / "linked-knob-retarget.gif"
    frames[0].save(gif_path, save_all=True, append_images=frames[1:],
                   duration=durations, loop=0, disposal=2, optimize=True)
    with Image.open(gif_path) as gif:
        assert gif.n_frames == len(frames)
        duration = sum((gif.seek(i), gif.info["duration"])[1] for i in range(gif.n_frames))
        print(f"Rendered {gif.width}×{gif.height} PNG and {gif.n_frames} GIF frames ({duration / 1000:.2f} s)")


if __name__ == "__main__":
    main(*map(Path, sys.argv[1:]))
