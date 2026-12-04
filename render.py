from pathlib import Path
import re

import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.patches import Patch


IDS = ["bass", "bass-fine", "full", "low-mid", "mid", "sub"]
COLORS = ["#397dbd", "#76b6d5", "#6d57a8", "#5c9573", "#d39c48", "#988678"]
ROOT = Path(__file__).resolve().parent


def measured_cells(path):
    cells = {}
    for line in path.read_text().splitlines():
        if ":phase :measure" not in line:
            continue
        bpm = int(float(re.search(r":bpm ([\d.]+)", line).group(1)))
        batches = {}
        for row in re.findall(r"\{([^{}]+)\}", line.partition(":rows [")[2]):
            fields = dict(re.findall(r":([\w-]+) :?([\w.-]+)", row))
            batches.setdefault(int(fields["seq"]), []).append(fields)
        assert list(batches) == [1, 2, 3, 4]
        for rows in batches.values():
            assert [row["id"] for row in rows] == IDS
        cells[bpm] = batches
    return cells


def milliseconds(row, key):
    return int(row[key]) / 1e6


figure, axes = plt.subplots(2, 2, figsize=(10.4, 6.2), sharex=True, sharey=True)
figure.patch.set_facecolor("#fbfaf7")
figure.subplots_adjust(left=0.085, right=0.98, top=0.82, bottom=0.19, hspace=0.25, wspace=0.10)
figure.text(0.085, 0.94, "Audio shape worker on Naut", fontsize=20, weight="bold", color="#1f252a")
figure.text(0.085, 0.89, "Stacks show finish CPU by LFO. Dots show elapsed time from handoff to the final shape.", fontsize=11, color="#434d55")

for row_index, trial in enumerate((1, 2)):
    cells = measured_cells(ROOT / "naut" / f"trace-{trial}.edn")
    for column, bpm in enumerate((70, 180)):
        ax = axes[row_index][column]
        batches = cells[bpm]
        ax.set_facecolor("#fbfaf7")
        ax.grid(axis="y", color="#e1e1de", linewidth=0.7)
        ax.set_axisbelow(True)
        ax.axhline(5.8, ls="--", color="#a24f52", linewidth=1.1)
        for sequence, rows in batches.items():
            previous = 0
            for color, entry in zip(COLORS, rows):
                cpu = milliseconds(entry, "finish-cpu-ns")
                ax.bar(sequence, cpu - previous, bottom=previous, width=0.55, color=color, zorder=2)
                previous = cpu
            ax.scatter(sequence, milliseconds(rows[-1], "handoff-to-ready-ns"), zorder=4, color="#1f252a", s=17)
        ax.set_title(f"Trial {trial}  ·  {bpm} BPM", loc="left", fontsize=11, color="#1f252a")
        ax.set_xticks([1, 2, 3, 4])
        ax.set_ylim(0, 9)
        ax.set_yticks([0, 2, 4, 6, 8])
        ax.tick_params(length=0, labelcolor="#434d55")
        for spine in ax.spines.values():
            spine.set_visible(False)
        if column == 0:
            ax.set_ylabel("Time (ms)")
        if row_index == 1:
            ax.set_xlabel("Measured bar")

legend = [Patch(facecolor=color, label=name) for name, color in zip(IDS, COLORS)]
legend += [Line2D([], [], color="#1f252a", marker="o", linestyle="none", label="Final shape ready"),
           Line2D([], [], color="#a24f52", linestyle="--", label="5.8 ms limit")]
figure.legend(handles=legend, loc="lower center", bbox_to_anchor=(0.53, 0.04), frameon=False, ncol=4, fontsize=9)
figure.savefig(ROOT / "naut-worker-cpu.png", dpi=180, facecolor=figure.get_facecolor())
