import json
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
from matplotlib.lines import Line2D

directory = Path(__file__).parent
rows = json.loads((directory / "historical-medians.json").read_text())
background = "#f7f8fb"
ink = "#17233b"
muted = "#40506b"
typed_colour = "#007d70"
general_colour = "#526786"
reference_colour = "#9a571c"

plt.rcParams.update({"font.family": "DejaVu Sans", "text.color": ink})
figure = plt.figure(figsize=(11.6, 6.7), facecolor=background)
axes = figure.add_axes((0.245, 0.195, 0.68, 0.56), facecolor=background)
positions = np.arange(len(rows))
typed = [row["typed"] for row in rows]
general = [row["general"] for row in rows]

axes.set_xlim(0, 72)
axes.set_ylim(6.6, -0.5)
axes.set_xticks(np.arange(0, 71, 10))
axes.set_yticks(positions, [row["label"] for row in rows])
axes.grid(axis="x", color="#dce4ef", linewidth=1, zorder=0)
axes.vlines(25, -0.5, 6.55, color=reference_colour, linestyle=(0, (5, 3)), linewidth=1.5, zorder=2)
axes.annotate("25 ms reference", (25, 1), xycoords=("data", "axes fraction"),
              xytext=(0, 7), textcoords="offset points", ha="center",
              va="bottom", color=reference_colour, size=10, weight="bold")
axes.hlines(positions, typed, general, color="#a6b8ca", linewidth=2, zorder=3)
axes.scatter(typed, positions, color=typed_colour, s=87, edgecolor=background, linewidth=1.4, zorder=4)
axes.scatter(general, positions, color=general_colour, s=87, marker="D", edgecolor=background, linewidth=1.4, zorder=4)

for position, typed_median, general_median in zip(positions, typed, general):
    axes.annotate(f"{typed_median:.2f}", (typed_median, position),
                  xytext=(8, 8), textcoords="offset points", ha="left",
                  va="bottom", size=11, weight="bold", color=typed_colour)
    axes.annotate(f"{general_median:.2f}", (general_median, position),
                  xytext=(9, 0), textcoords="offset points", ha="left",
                  va="center", size=11, weight="bold", color=general_colour)

axes.tick_params(axis="x", length=0, pad=9, labelsize=10, colors=muted)
axes.tick_params(axis="y", length=0, pad=11, labelsize=11, colors=ink)
axes.set_xlabel("Median complete show tick (ms)", color=muted, size=11, labelpad=10)
for spine in axes.spines.values():
    spine.set_visible(False)

figure.text(0.055, 0.91, "Colour modifiers on 2,048 RGB pixels", size=25, weight="bold")
figure.text(0.055, 0.858, "Same-run comparison on a shared Apple M4 Pro, 28 November 2026",
            size=12, color=muted)
legend = [
    Line2D([], [], linestyle="none", marker="o", markersize=8, color=typed_colour,
           label="Typed columns"),
    Line2D([], [], linestyle="none", marker="D", markersize=8, color=general_colour,
           label="Forced general path"),
]
figure.legend(handles=legend, loc="upper left", bbox_to_anchor=(0.047, 0.827),
              ncol=2, fontsize=11, frameon=False, handletextpad=0.25, columnspacing=1.5)

figure.text(0.055, 0.078,
            "300 measured ticks per lane · Each pair produced identical ArtDMX on every frame.",
            size=10, color=muted)
figure.text(0.055, 0.045,
            "Archived EDN for Tolglow #929, final after run · Tolglow f58f95fe / Afterglow 1afe5dd2",
            size=9, color=muted)

output = directory / "pixel-modifiers-m4-pro.png"
figure.savefig(output, dpi=145, facecolor=background,
               metadata={"Description": "Historical same-run full show tick medians for Tolglow #929. "
                          "Source: https://github.com/tolgraven/tolglow/blob/e7b4dc56/"
                          "docs/benchmarks/2026-11-28-pixel-modifiers.edn"})
