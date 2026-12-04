"""Render the exact sampled bytes from capture.json into PR-sized PNG and GIF."""
import base64
import io
import json
import sys
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.ticker import MultipleLocator
from PIL import Image

INK = "#202c31"
MUTED = "#475960"
PAPER = "#f3f5f4"
WHITE = "#ffffff"
GRID = "#dde4e2"
TRACE = "#176657"
BLOCK = "#9e4535"
HUMAN = "#514a86"
BAR = "#806e4c"
HOLD = "#f5eae2"

plt.rcParams.update({"font.family": "DejaVu Sans", "text.color": INK, "axes.labelcolor": MUTED,
                     "xtick.color": MUTED, "ytick.color": MUTED})


def check_capture(capture):
    for case in capture["cases"]:
        packets = case["packets"]
        for index, entry in enumerate(packets):
            raw = base64.b64decode(entry["artdmx-base64"], validate=True)
            assert raw[:8] == b"Art-Net\x00" and raw[8:10] == b"\x00P"
            assert len(raw) == entry["length"] == 18 + int.from_bytes(raw[16:18], "big")
            assert int.from_bytes(raw[14:16], "little") + 1 == entry["universe"] == 1
            assert raw[12] == entry["sequence-byte"] and index == entry["index"]
            assert raw[18] == entry["channel-1"]
        for row in case["records"]:
            packet = packets[row["last-packet-index"]]
            assert packet["logical-ms"] <= row["logical-ms"]
            assert packet["channel-1"] == row["channel-1"]
            assert abs(row["beat"] - row["logical-ms"] / 500) < 1e-7
    assert {case["name"] for case in capture["cases"]} == {"direct", "scheduled"}


def status(row):
    return (row.get("receipt") or {}).get("status")


def refused(row):
    receipt = row.get("receipt") or {}
    return "rate-limited" in (receipt.get("code"), receipt.get("reason"))


def draw_axis(ax, case, progress):
    all_rows = case["records"]
    events = {r["action"]: r for r in all_rows}
    rows = [r for r in all_rows if r["beat"] <= progress + 1e-9]
    bar = events["next-bar"]["beat"]
    direct = case["name"] == "direct"
    hold_start = events["agent-third" if direct else "scheduled-set-refused"]["beat"]
    ax.set(xlim=(-0.12, 5.50), ylim=(-12, 268), yticks=[0, 64, 128, 192, 255])
    ax.xaxis.set_major_locator(MultipleLocator(1))
    ax.set_ylabel("DMX byte", fontsize=11, labelpad=13)
    ax.set_facecolor(WHITE)
    ax.set_axisbelow(True)
    ax.grid(axis="y", color=GRID, linewidth=.75)
    ax.grid(axis="x", color=GRID, linewidth=.55, alpha=.75)
    for spine in ax.spines.values():
        spine.set_visible(False)
    ax.tick_params(axis="both", length=0, labelsize=11, pad=5)
    ax.axvline(bar, color=BAR, linewidth=1.1, linestyle=(0, (5, 4)), alpha=.85, zorder=1)
    ax.text(bar + .07, 243, "Bar 2", color=BAR, fontsize=10.5, ha="left", va="center")

    if progress >= hold_start:
        ax.axvspan(hold_start, min(bar, progress), color=HOLD, alpha=.88, linewidth=0, zorder=0)
    if rows:
        beats = [r["beat"] for r in rows]
        values = [r["channel-1"] for r in rows]
        ax.step(beats, values, where="post", linewidth=2.7, color=TRACE, zorder=3)
        measured = [r for r in rows if r["new-packets"]]
        ax.scatter([r["beat"] for r in measured], [r["channel-1"] for r in measured],
                   s=15, color=TRACE, linewidths=0, zorder=4)

    blocked = [r for r in rows if refused(r)]
    ax.scatter([r["beat"] for r in blocked], [r["channel-1"] for r in blocked],
               s=89, marker="X", color=BLOCK, edgecolors=WHITE, linewidth=1.0, zorder=6)
    human = [r for r in rows if r["action"] in {"push-override", "repl-override"} and status(r) == "accepted"]
    ax.scatter([r["beat"] for r in human], [r["channel-1"] for r in human],
               s=68, marker="s", color=HUMAN, edgecolors=WHITE, linewidth=1.0, zorder=6)

    def note(event, label, at, color=INK, right=False):
        row = events[event]
        if row["beat"] > progress + 1e-9:
            return
        ax.annotate(label, (row["beat"], row["channel-1"]), xytext=at,
                    textcoords="data", size=10.5, color=color, ha="right" if right else "left",
                    va="center", zorder=7, annotation_clip=False,
                    bbox={"boxstyle": "round,pad=.23", "facecolor": WHITE, "edgecolor": "none", "alpha": .96},
                    arrowprops={"arrowstyle": "-", "shrinkA": 4, "shrinkB": 6, "color": color, "linewidth": .8})

    if direct:
        first_refused = events["agent-third"]["channel-1"]
        note("agent-third", f"Third agent write refused\nDimmer holds at {first_refused}",
             (1.35, 239), BLOCK)
        note("next-bar", f"Agent write accepted\nDimmer changes to {events['next-bar']['channel-1']}",
             (3.10, 52), TRACE)
        note("repl-override", "Push 3 and REPL\nboth accepted", (5.31, 98), HUMAN, right=True)
    else:
        note("ramp-start", "First ramp accepted", (.28, 103), TRACE)
        note("ramp-start-refused", "Scheduled set and\nramp start refused", (1.89, 229), BLOCK)
        note("next-bar", "Scheduled set fires\non the new bar", (3.16, 81), TRACE)


def render(capture, progress, final=False):
    fig = plt.figure(figsize=(12.2, 8.35), dpi=112, facecolor=PAPER)
    fig.text(.075, .952, "Agent retarget limit on a dimmer", fontsize=25, weight="semibold")
    fig.text(.075, .916, "Two allowed retargets per destination per bar, shared by agents at 120 BPM",
             fontsize=13, color=MUTED)
    legend = [Line2D([0], [0], color=TRACE, linewidth=2.5, marker="o", markersize=4, label="Captured dimmer"),
              Line2D([0], [0], linestyle="", marker="X", color=BLOCK, markersize=8, label="Agent write refused"),
              Line2D([0], [0], linestyle="", marker="s", color=HUMAN, markersize=7, label="Operator write accepted"),
              Line2D([0], [0], linestyle=(0, (5, 4)), color=BAR, linewidth=1, label="Bar line")]
    fig.legend(handles=legend, loc="upper left", bbox_to_anchor=(.068, .888), frameon=False,
               ncol=4, fontsize=10.5, handlelength=1.75, columnspacing=1.85)
    direct, scheduled = capture["cases"]
    fig.text(.075, .817, "Direct writes in 4/4", fontsize=14, weight="semibold")
    ax1 = fig.add_axes([.076, .55, .874, .25])
    draw_axis(ax1, direct, progress)
    fig.text(.075, .477, "Scheduled writes in 3/4", fontsize=14, weight="semibold")
    ax2 = fig.add_axes([.076, .206, .874, .25])
    draw_axis(ax2, scheduled, progress)
    ax2.set_xlabel("Transport beat", fontsize=11, labelpad=10)

    fig.text(.076, .115, "Synthetic show and command sources · Real ArtDMX encoding · Universe 1, channel 1",
             fontsize=10.5, color=MUTED)
    fig.text(.076, .087, "Markers show captured bytes. Steps carry the last sample between logical owner ticks.",
             fontsize=10.5, color=MUTED)
    fig.text(.076, .053, f"Tolglow {capture['tolglow-revision'][:10]}   •   Afterglow {capture['afterglow-revision'][:10]}",
             fontsize=9.2, color=MUTED, family="DejaVu Sans Mono")
    if not final:
        fig.text(.949, .052, f"Beat {progress:.2f}", fontsize=9.9, color=MUTED, ha="right", family="DejaVu Sans Mono")
    image = io.BytesIO()
    fig.savefig(image, format="png", dpi=fig.dpi)
    plt.close(fig)
    image.seek(0)
    return image


def main(file, output):
    capture = json.loads(Path(file).read_text())
    check_capture(capture)
    out = Path(output)
    out.mkdir(parents=True, exist_ok=True)
    end = max(r["beat"] for case in capture["cases"] for r in case["records"])
    with render(capture, end, final=True) as image:
        (out / "agent-retarget-capture.png").write_bytes(image.getvalue())

    frames, durations = [], []
    interesting = {round(r["beat"], 3) for case in capture["cases"] for r in case["records"]
                   if r["action"] not in {"sample", "launch", "schedule"}}
    keyframes = sorted({round(i * .20, 3) for i in range(28) if i * .20 <= end} | interesting | {end})
    for beat in keyframes:
        with render(capture, beat) as image:
            frames.append(Image.open(image).convert("P", palette=Image.Palette.ADAPTIVE, colors=96))
        durations.append(230 if beat in interesting else 115)
    durations[-1] = 1150
    animation = out / "agent-retarget-capture.gif"
    frames[0].save(animation, save_all=True, append_images=frames[1:],
                   duration=durations, loop=0, disposal=2, optimize=True)
    with Image.open(animation) as gif:
        encoded_duration = 0
        for index in range(gif.n_frames):
            gif.seek(index)
            encoded_duration += gif.info["duration"]
        print(f"Verified {sum(len(case['packets']) for case in capture['cases'])} raw packets; "
              f"rendered {gif.n_frames} GIF frames ({encoded_duration / 1000:.2f} s).")



if __name__ == "__main__":
    main(*sys.argv[1:])
