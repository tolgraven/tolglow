"""Draw the measured tick-envelope comparison and committed-state readback."""
import argparse
import json
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.patches import Patch

parser = argparse.ArgumentParser()
parser.add_argument("report", type=Path)
parser.add_argument("output", type=Path)
parser.add_argument("--candidate", required=True)
args = parser.parse_args()

report = json.loads(args.report.read_text(encoding="utf-8"))
samples = report["pilots"]["phone-pilot"]["samples"]
assert samples == report["pilots"]["mac-pilot"]["samples"]
cases = [
    ("red-2023-frame-33", "2023 red show"),
    ("sweep-04", "4 washes, 4 holds"),
    ("sweep-05", "5 washes, 5 holds"),
    ("sweep-06", "6 washes, 6 holds"),
    ("dense-holds-before", "96 washes, 320 holds"),
]

plt.rcParams.update({"font.family": "DejaVu Sans", "font.size": 11, "text.color": "#243041"})
figure = plt.figure(figsize=(13.2, 6.3), facecolor="#fbfcfe", layout=None)
figure.text(.07, .933, "Measured tick snapshots", fontsize=25, weight="bold", color="#16253a")
figure.text(.071, .882, "Exact canonical JSON token counts on both pinned Qwen2.5-Coder pilots",
            fontsize=12, color="#41556d")
figure.text(.071, .068,
            f"Observation source 51cabfbe56a5 → {args.candidate[:12]}   ·   Seed 217 for the 2023 red show   ·   Held washes exercised through owner commands",
            fontsize=8.8, color="#53677e")

before_color = "#a7c0d9"
after_color = "#146660"
budget_color = "#a83e37"
left = figure.add_axes([.205, .25, .44, .54], facecolor="#fbfcfe")

for position, (key, label) in enumerate(cases):
    previous = samples[f"{key}-before-tick"]["tokens"]
    candidate = samples[f"{key}-after-tick"]["tokens"]
    left.barh(position - .15, previous, .24, color=before_color, zorder=3)
    left.barh(position + .15, candidate, .24, color=after_color, zorder=3)
    for tokens, offset, color, inside in ((previous, -.15, "#425673", "#263952"),
                                         (candidate, .15, after_color, "#ffffff")):
        near_line = 750 <= tokens < 800
        left.text(tokens - 11 if near_line else tokens + 9, position + offset, f"{tokens:,}",
                  va="center", ha="right" if near_line else "left", fontsize=9.6,
                  weight="semibold", color=inside if near_line else color)

left.set_yticks(range(len(cases)), [label for _, label in cases])
left.set_ylim(len(cases) - .55, -.55)
left.set_xlim(0, 1030)
left.set_xticks(range(0, 1001, 200))
left.set_xlabel("Measured tokens", color="#41556d", labelpad=9, fontsize=10)
left.tick_params(axis="both", colors="#41556d", length=0, pad=8)
left.spines[:].set_visible(False)
left.set_axisbelow(True)
left.grid(axis="x", color="#dce5ee", linewidth=.8)
left.axvline(800, color=budget_color, linestyle=(0, (3, 3)), linewidth=1.5, zorder=2)
left.legend(
    handles=[Patch(color=before_color, label="Before"),
             Patch(color=after_color, label="After"),
             Line2D([0], [0], color=budget_color, linestyle=(0, (3, 3)), label="800-token target")],
    loc="lower left", bbox_to_anchor=(-.03, 1.025), ncol=3, frameon=False,
    handlelength=1.45, columnspacing=1.55, borderpad=0, fontsize=9.6)

right = figure.add_axes([.713, .20, .245, .62], facecolor="#eef4fa")
right.set_xlim(0, 1)
right.set_ylim(0, 1)
right.set_xticks([])
right.set_yticks([])
right.spines[:].set_visible(False)
right.text(.075, .88, "Dense snapshot readback", weight="bold", fontsize=14, color="#16253a")
dense = samples["dense-holds-before-after-tick"]
run_page = samples["dense-holds-before-run-continuation"]["page_rows"]
hold_page = samples["dense-holds-before-hold-continuation"]["page_rows"]
hold_tail = samples["dense-holds-before-hold-continuation-tail"]["page_rows"]
run_count = dense["inline_run"] + run_page
hold_count = dense["inline_holds"] + hold_page + hold_tail
right.text(.075, .779, f"{run_count} running instances", weight="semibold", fontsize=11.1)
right.text(.075, .698, f'{dense["inline_run"]} inline + {run_page} in one page', fontsize=10.6, color="#41556d")
right.hlines(y=.615, xmin=.075, xmax=.925, color="#cbd8e7", linewidth=.9)
right.text(.075, .507, f"{hold_count} active performer holds", weight="semibold", fontsize=11.1)
right.text(.075, .426, f'{dense["inline_holds"]} inline + {hold_page} and {hold_tail} in two pages',
           fontsize=10.6, color="#41556d")
right.text(.075, .213, "Pages preserved the snapshot’s", fontsize=9.7, color="#41556d")
right.text(.075, .154, "frame, token and digest.", fontsize=9.7, color="#41556d")

figure.savefig(args.output, dpi=180, facecolor=figure.get_facecolor())
