from __future__ import annotations

import argparse
import io
import math
import re
from dataclasses import dataclass
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.ticker import MultipleLocator
from PIL import Image


BASELINE = "#3b5072"
CANDIDATE = "#007767"
INK = "#192840"
MUTED = "#495b71"
GRID = "#dce4ed"
ARMS = ("A0", "B1", "B2", "A2")
METRICS = ("wall-ms", "cpu-ms", "bytes")
NUMBER = r"-?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?"
SAMPLE = rf"\[({NUMBER}) ({NUMBER}) ({NUMBER})\]"


@dataclass(frozen=True)
class Run:
    arm: str
    wall: tuple[float, ...]
    cpu: tuple[float, ...]
    allocation: tuple[int, ...]

    @property
    def candidate(self) -> bool:
        return self.arm.startswith("B")

    @property
    def label(self) -> str:
        return f"{self.arm}  {'Candidate' if self.candidate else 'Baseline'}"

    @property
    def color(self) -> str:
        return CANDIDATE if self.candidate else BASELINE


def percentile(values, fraction):
    return sorted(values)[math.ceil(fraction * len(values)) - 1]


def read_run(directory: Path, arm: str) -> Run:
    path = directory / f"c1-2048-{arm}.edn"
    source = path.read_text()
    match = re.search(r":observations \[((?:\[[^\[\]]+\]\s*)+)\]", source)
    if not match:
        raise ValueError(f"{path} has no observation vector")
    sample_rows = re.findall(SAMPLE, match.group(1))
    count = re.search(r":samples (\d+)", source)
    if not count or len(sample_rows) != int(count.group(1)):
        raise ValueError(f"{path} observation count differs from its receipt")
    elapsed, cpu, allocated = zip(*sample_rows)
    run = Run(arm, tuple(map(float, elapsed)), tuple(map(float, cpu)), tuple(map(int, allocated)))
    for metric, values in zip(METRICS, (run.wall, run.cpu, run.allocation), strict=True):
        for p in (50, 95, 99):
            receipt = re.search(rf":{metric} \{{[^}}]*?:p{p} ({NUMBER})", source)
            if not receipt or float(receipt.group(1)) != percentile(values, p / 100):
                raise ValueError(f"{path} {metric} p{p} disagrees with the observations")
    return run


def configure():
    plt.rcParams.update({
        "font.family": "DejaVu Sans",
        "font.size": 11,
        "axes.labelcolor": MUTED,
        "axes.edgecolor": GRID,
        "xtick.color": MUTED,
        "ytick.color": MUTED,
        "figure.facecolor": "white",
        "axes.facecolor": "white",
        "text.color": INK,
    })


def allocation_panel(figure, runs):
    figure.text(0.061, 0.837, "Median allocation per resolve", fontsize=14, weight="bold")
    saved = percentile(runs[0].allocation, 0.5) - percentile(runs[1].allocation, 0.5)
    repeat = percentile(runs[3].allocation, 0.5) - percentile(runs[2].allocation, 0.5)
    if repeat != saved:
        raise ValueError("The repeats differ in allocation reduction")
    figure.text(0.94, 0.838, f"{saved:,} fewer bytes in each candidate arm",
                ha="right", fontsize=10.5, color=CANDIDATE, weight="bold")
    axis = figure.add_axes((0.212, 0.663, 0.727, 0.143))
    positions = range(len(runs))
    values = [percentile(run.allocation, 0.5) / 1_000_000 for run in runs]
    axis.barh(positions, values, color=[run.color for run in runs], height=0.54)
    axis.set_yticks(positions, [run.label for run in runs])
    axis.invert_yaxis()
    axis.set_xlim(0, 4.25)
    axis.set_xticks(range(5), ["0", "1", "2", "3", "4 MB"])
    axis.set_axisbelow(True)
    axis.grid(axis="x", color=GRID, linewidth=0.8)
    axis.tick_params(length=0, pad=7, labelsize=10.5)
    for row, value in zip(positions, values):
        axis.text(value + 0.065, row, f"{value:.2f} MB", weight="bold", fontsize=10.5,
                  va="center")
    for spine in axis.spines.values():
        spine.set_visible(False)


def timing_panels(figure, runs, visible, upper_bottom, lower_bottom, height, label_size):
    count = len(runs[0].cpu)
    maximum = 10 * math.ceil(max(max(run.wall + run.cpu) for run in runs) / 10)
    for index, run in enumerate(runs):
        left = 0.079 if index % 2 == 0 else 0.556
        bottom = upper_bottom if index < 2 else lower_bottom
        axis = figure.add_axes((left, bottom, 0.383, height))
        calls = range(1, visible + 1)
        axis.plot(calls, run.wall[:visible], color=run.color, alpha=0.6,
                  linewidth=0.95, linestyle=(0, (2, 1.45)))
        axis.plot(calls, run.cpu[:visible], color=run.color, linewidth=1.1)
        axis.set_xlim(1, count)
        axis.set_ylim(0, maximum)
        axis.set_xticks([1, 40, 80, 120, 160])
        axis.tick_params(axis="x", labelbottom=index >= 2)
        axis.yaxis.set_major_locator(MultipleLocator(20))
        axis.tick_params(length=0, pad=5, labelsize=label_size)
        axis.set_axisbelow(True)
        axis.grid(color=GRID, linewidth=0.75)
        axis.spines["top"].set_visible(False)
        axis.spines["right"].set_visible(False)
        if index % 2 == 0:
            axis.set_ylabel("Milliseconds", fontsize=label_size)
        axis.set_title(run.label, loc="left", fontweight="bold", fontsize=label_size + 1,
                       color=run.color, pad=8)
        if visible == count:
            p50, p95 = (percentile(run.cpu, p) for p in (0.5, 0.95))
            axis.text(1, 1.04, f"CPU p50 {p50:.2f}  /  p95 {p95:.2f} ms",
                      transform=axis.transAxes, ha="right", fontsize=label_size - 0.8,
                      color=MUTED)


def timing_legend(figure, y):
    items = (
        Line2D([0], [0], color=INK, linewidth=1.4, label="Thread CPU"),
        Line2D([0], [0], color=MUTED, alpha=0.65, linewidth=1.2,
               linestyle=(0, (2, 1.45)), label="Elapsed"),
    )
    figure.legend(handles=items, loc="upper right", bbox_to_anchor=(0.945, y),
                  frameon=False, borderaxespad=0, ncols=2, fontsize=10)


def static_comparison(runs, output):
    figure = plt.figure(figsize=(11.2, 8.3), dpi=115)
    figure.text(0.060, 0.939, "Fixture resolution in the weighted rig",
                fontsize=24, weight="bold")
    figure.text(0.061, 0.893,
                "2,048 RGBW pixels · 64 moving heads · Linux / Java 21 C1 · 160 calls per arm",
                fontsize=11.5, color=MUTED)
    allocation_panel(figure, runs)
    figure.text(0.061, 0.575, "Per-call timing in run order", fontsize=14, weight="bold")
    timing_legend(figure, 0.582)
    timing_panels(figure, runs, len(runs[0].cpu), 0.333, 0.092, 0.196, 10)
    figure.text(0.51, 0.043, "Measured resolver call", ha="center", fontsize=10.5, color=MUTED)
    figure.savefig(output)
    plt.close(figure)


def sequence_frame(runs, visible):
    figure = plt.figure(figsize=(7.8, 5.0), dpi=110)
    figure.text(0.061, 0.933, "Fixture resolver replay", fontsize=18, weight="bold")
    figure.text(0.061, 0.872, f"Measured calls 1–{visible} of 160 per arm · Linux / Java 21 C1",
                fontsize=9.5, color=MUTED)
    timing_legend(figure, 0.943)
    timing_panels(figure, runs, visible, 0.501, 0.106, 0.289, 8.5)
    figure.text(0.51, 0.036, "Measured resolver call", ha="center", fontsize=9, color=MUTED)
    with io.BytesIO() as buffer:
        figure.savefig(buffer, format="png")
        buffer.seek(0)
        image = Image.open(buffer).convert("RGB")
    plt.close(figure)
    return image


def timing_sequence(runs, output):
    count = len(runs[0].cpu)
    end = sequence_frame(runs, count)
    palette = end.quantize(colors=128)
    frames = [
        sequence_frame(runs, visible).quantize(palette=palette, dither=Image.Dither.NONE)
        for visible in range(8, count, 8)
    ]
    frames.append(palette)
    frames[0].save(output, save_all=True, append_images=frames[1:], loop=0, optimize=True,
                   duration=[145] * (len(frames) - 1) + [1750], disposal=1)


def main():
    parser = argparse.ArgumentParser(description="Plot fixture resolver receipts already on disk.")
    parser.add_argument("archive", type=Path)
    args = parser.parse_args()
    configure()
    runs = [read_run(args.archive, arm) for arm in ARMS]
    if not all(len(run.cpu) == 160 for run in runs):
        raise ValueError("This comparison requires the original 160-sample arms")
    static_comparison(runs, args.archive / "resolver-comparison.png")
    timing_sequence(runs, args.archive / "resolver-sequence.gif")


if __name__ == "__main__":
    main()
