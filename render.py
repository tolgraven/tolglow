from pathlib import Path
import re

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.ticker import MultipleLocator
from PIL import Image


ROOT = Path(__file__).resolve().parent
JOB_ORDER = ["bass", "bass-fine", "full", "low-mid", "mid", "sub"]
JOB_LABELS = ["Bass", "Bass fine", "Full band", "Low mid", "Mid", "Sub-bass"]
PAIRS = re.compile(r"\{:(reference|candidate) \{([^{}]+)\}, :(reference|candidate) \{([^{}]+)\}\}")
SCORES = re.compile(r":([\w-]+) (\d+)")
TEMPO = re.compile(r"^\{:bpm (70|180)\.0, :summary ")
BG = "#f8f9fc"
INK = "#142138"
MUTED = "#475773"
GRID = "#d8dfeb"
REFERENCE = "#994331"
CANDIDATE = "#07675c"


def load_measurements():
    measurements = []
    repeat = 0
    for row in (ROOT / "linux-verification.log").read_text().splitlines():
        if row.startswith("{:paired-worker-cpu-repeat"):
            repeat = int(row.split()[-1].rstrip("}"))
        match = TEMPO.match(row)
        if match is None:
            continue
        raw_pairs = row.split(", :pairs [", 1)[1]
        pairs = []
        for first, first_scores, second, second_scores in PAIRS.findall(raw_pairs):
            pair = {
                arm: {job: int(value) for job, value in SCORES.findall(observed)}
                for arm, observed in [(first, first_scores), (second, second_scores)]
            }
            assert all(set(job_cpu) == set(JOB_ORDER) for job_cpu in pair.values())
            pairs.append(pair)
        assert len(pairs) == 192
        measurements.append((int(match.group(1)), repeat, pairs))
    assert len(measurements) == 4
    return measurements


def median(timings):
    ordered = sorted(timings)
    return ordered[len(ordered) // 2]


def total(job_cpu):
    return sum(job_cpu.values())


def prepare(title, subtitle, height=4.6):
    fig = plt.figure(figsize=(10.2, height), facecolor=BG, dpi=130)
    fig.text(0.065, 0.89, title, fontsize=25, weight="bold", color=INK)
    fig.text(0.065, 0.815, subtitle, fontsize=12, color=MUTED)
    return fig


def style_axis(ax):
    ax.set_facecolor(BG)
    for spine in ax.spines.values():
        spine.set_visible(False)
    ax.tick_params(axis="both", length=0, labelsize=11, colors=MUTED)
    ax.xaxis.set_major_locator(MultipleLocator(0.5))
    ax.set_axisbelow(True)
    ax.grid(axis="x", color=GRID, linewidth=1)


def render_still(measurements):
    fig = prepare("The audio shape worker spent less CPU",
                  "Six prepared jobs per batch  ·  192 paired measurements per row")
    ax = fig.add_axes((0.21, 0.22, 0.72, 0.49))
    style_axis(ax)
    ax.set_xlim(0, 2.7)
    ax.set_ylim(-0.65, 3.65)
    ax.set_yticks(range(4), [f"{bpm} BPM  /  repeat {repeat}" for bpm, repeat, _ in measurements])
    ax.invert_yaxis()
    ax.set_xlabel("Sum of six finish calls (ms, median)", color=MUTED, loc="right", labelpad=9)
    for index, (_, _, pairs) in enumerate(measurements):
        reference = median(total(pair["reference"]) for pair in pairs) / 1e6
        candidate = median(total(pair["candidate"]) for pair in pairs) / 1e6
        ax.plot([candidate, reference], [index, index], color="#a8b7c9", linewidth=3, zorder=2)
        ax.scatter(reference, index, s=100, marker="o", color=REFERENCE, zorder=3)
        ax.scatter(candidate, index, s=100, marker="D", color=CANDIDATE, zorder=3)
        ax.text(reference + 0.07, index, f"{reference:.3f}", va="center", color=REFERENCE, weight="bold")
        ax.text(candidate - 0.07, index, f"{candidate:.3f}", ha="right", va="center", color=CANDIDATE, weight="bold")
    fig.text(0.066, 0.07, "◆  Kernel patch", fontsize=11, weight="bold", color=CANDIDATE)
    fig.text(0.235, 0.07, "●  Existing kernel", fontsize=11, weight="bold", color=REFERENCE)
    fig.text(0.945, 0.07, "Linux / Java 21  ·  Worker CPU only", fontsize=10, ha="right", color=MUTED)
    fig.savefig(ROOT / "worker-cpu.png", facecolor=BG)
    plt.close(fig)


def median_pair(pairs):
    def saving(pair):
        return total(pair["reference"]) - total(pair["candidate"])

    midpoint = median(saving(pair) for pair in pairs)
    return min(enumerate(pairs, 1), key=lambda entry: abs(saving(entry[1]) - midpoint))


def order_frame(tempo, pair_number, pair, count, limit):
    fig = prepare("CPU through the six-job audio queue",
                  f"{tempo} BPM  ·  Observed matched batch {pair_number} of 192",
                  height=4.2)
    ax = fig.add_axes((0.19, 0.26, 0.74, 0.46))
    style_axis(ax)
    ax.set_xlim(0, limit)
    ax.set_ylim(-0.68, 1.68)
    ax.set_yticks([1, 0], ["Existing kernel", "Kernel patch"])
    ax.set_xlabel("Accumulated finish-call CPU (ms)", color=MUTED, loc="right", labelpad=9)
    for y, arm, color in [(1, "reference", REFERENCE), (0, "candidate", CANDIDATE)]:
        position = 0.0
        for ordinal, job in enumerate(JOB_ORDER[:count], start=1):
            milliseconds = pair[arm][job] / 1e6
            fill = color if ordinal == count else color + "80"
            ax.barh(y, milliseconds, left=position, height=0.36,
                    color=fill, edgecolor=BG, linewidth=0.85)
            position += milliseconds
        ax.text(position + 0.04, y, f"{position:.3f}", va="center", color=color, weight="bold")
    fig.text(0.064, 0.085, f"{count} of 6  ·  {JOB_LABELS[count - 1]}", fontsize=12, color=INK, weight="bold")
    fig.text(0.945, 0.085, "Each step advances one shape callback", fontsize=10, ha="right", color=MUTED)
    fig.canvas.draw()
    frame = Image.frombytes("RGBA", fig.canvas.get_width_height(), bytes(fig.canvas.buffer_rgba())).convert("RGB")
    plt.close(fig)
    return frame


def render_gif(measurements):
    selected = [(tempo, *median_pair(pairs)) for tempo, repeat, pairs in measurements if repeat == 1]
    limit = max(total(pair["reference"]) / 1e6 for _, _, pair in selected) + 0.36
    frames = []
    durations = []
    for tempo, pair_number, pair in selected:
        for count in range(1, 7):
            frames.append(order_frame(tempo, pair_number, pair, count, limit))
            durations.append(1600 if count == 6 else 540)
    frames[0].save(ROOT / "worker-order.gif", save_all=True, append_images=frames[1:],
                   duration=durations, loop=0, optimize=True)


if __name__ == "__main__":
    data = load_measurements()
    render_still(data)
    render_gif(data)
