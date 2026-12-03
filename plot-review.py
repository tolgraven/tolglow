import csv
from pathlib import Path

import matplotlib.pyplot as plt


ROOT = Path(__file__).parent
CASES = (
    ("human-pulses-with-neutral-agent-max", "Human pulse with a zero MAX agent write"),
    ("agent-pulses-from-shared-parent", "Agent pulse on eight heads’ shared dimmer"),
    ("repeated-crossings-on-one-eighth-of-rig", "Repeated rises on one of eight heads"),
)


def read_samples(name):
    with (ROOT / name).open(newline="") as source:
        rows = list(csv.DictReader(source))
    return {
        case: [
            (
                int(row["time_ms"]),
                int(row["off_red"]) * int(row["off_parent"]) / 255,
                int(row["on_red"]) * int(row["on_parent"]) / 255,
            )
            for row in rows
            if row["case"] == case
        ]
        for case, _ in CASES
    }


def main():
    original = read_samples("review-original.csv")
    corrected = read_samples("review-corrected.csv")
    figure, axes = plt.subplots(3, 2, sharex=True, sharey=True, figsize=(11, 6.7), dpi=132)
    figure.patch.set_facecolor("#f6f7fb")
    figure.suptitle("Owner luminance guard · reviewer’s three packet captures", x=0.07, ha="left",
                    fontsize=16, fontweight="bold", color="#18243a")
    figure.text(0.07, 0.905, "48 samples at 25 ms per capture · fixed traces from an in-memory sink",
                color="#44526b", fontsize=10)
    for i, (case, title) in enumerate(CASES):
        for j, (samples, version) in enumerate(((original, "Original draft"), (corrected, "Corrected draft"))):
            ax = axes[i, j]
            times, expected, actual = zip(*samples[case], strict=True)
            ax.step(times, expected, where="post", color="#527283", lw=2.1, alpha=0.7, label="Guard off")
            ax.step(times, actual, where="post", color="#a13b29",
                    lw=1.5, linestyle="--", label="Guard on")
            ax.set_title(f"{version}   ·   {title}", fontsize=9.5, loc="left", pad=6)
            ax.set_yticks([0, 255])
            ax.set_ylim(-20, 286)
            ax.set_xlim(0, 1175)
            ax.set_facecolor("#ffffff")
            ax.grid(axis="x", color="#dce3ed", lw=0.6)
            ax.spines[["top", "right"]].set_visible(False)
    figure.legend(*axes[0, 0].get_legend_handles_labels(), loc="upper right",
                  bbox_to_anchor=(0.975, 0.933), ncols=2, fontsize=9, frameon=False)
    figure.supxlabel("Elapsed time (ms)", y=0.05, color="#26354a", fontsize=10)
    figure.supylabel("Red output (DMX units)", x=0.035, color="#26354a", fontsize=10)
    figure.text(0.075, 0.012, "Shared-dimmer row uses child red × parent dimmer ÷ 255.", fontsize=8.5, color="#44526b")
    figure.subplots_adjust(left=0.09, right=0.97, top=0.848, bottom=0.125, hspace=0.54, wspace=0.12)
    figure.savefig(ROOT / "review-captures.png")
    plt.close(figure)


if __name__ == "__main__":
    main()
