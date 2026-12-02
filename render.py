#!/usr/bin/env python3
"""Render the capture-only launch-preparation comparison."""

import json
import os
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

PAGE, CARD, INK = "#F2F4F7", "#FFFFFF", "#1A2940"
MUTED, LINE, BLUE = "#415472", "#DCE3ED", "#31587A"
OLD, OLD_LIGHT = "#A93C27", "#FCECE8"
NEW, NEW_LIGHT = "#146447", "#E8F4EE"
FONT_DIR = Path(os.environ.get("TOL938_FONT_DIR", "/usr/share/fonts/truetype/dejavu"))


def font(size, bold=False):
    return ImageFont.truetype(str(FONT_DIR / ("DejaVuSans-Bold.ttf" if bold else "DejaVuSans.ttf")), size)


def read_report(path):
    with path.open() as stream:
        return json.load(stream)


def checkpoint(report, name):
    return report["work"]["checkpoints"][name]


def waiting(report, name):
    point = checkpoint(report, name)
    field = "coalesced-batches-waiting" if report["mode"] == "repaired" else "worker-tasks-waiting"
    return point[field]


def render(archived, repaired, *, stage="complete"):
    image = Image.new("RGB", (1180, 644), PAGE)
    draw = ImageDraw.Draw(image)

    def label(x, y, value, size=17, *, color=INK, bold=False, anchor="lt"):
        draw.text((x, y), value, fill=color, font=font(size, bold), anchor=anchor)

    def pane(bounds, fill=CARD, width=1, outline=LINE, radius=17):
        draw.rounded_rectangle(bounds, radius=radius, fill=fill, outline=outline, width=width)

    label(44, 37, "TOLGLOW  /  PR #938", 15, color=BLUE, bold=True)
    label(44, 69, "Grid launches with a blocked worker", 42, bold=True)
    label(44, 126, "Capture-only replay against inline admission", 18, color=MUTED)

    pane((44, 169, 614, 548))
    pane((632, 169, 1136, 548))

    label(70, 196, "Preparation backlog", 25, bold=True)
    label(70, 232, "Waiting batches while the first batch is blocked", 16, color=MUTED)
    for x, name, color in [(433, "Archived", OLD), (543, "Repaired", NEW)]:
        label(x, 281, name, 15, color=color, bold=True, anchor="mt")

    samples = [
        (319, "Worker enters", "worker-blocked"),
        (373, "After eight accepted cue edits", "after-eight-edits"),
        (427, "After near burst fires", "after-near-boundary"),
    ]
    for y, name, key in samples:
        draw.line((70, y - 10, 588, y - 10), fill=LINE)
        label(70, y + 9, name, 16, color=MUTED)
        label(433, y + 3, str(waiting(archived, key)), 24, color=OLD, bold=True, anchor="mt")
        if stage != "archived":
            if stage == "repaired":
                pane((515, y - 1, 571, y + 38), fill=NEW_LIGHT, outline=NEW_LIGHT, radius=7)
            label(543, y + 3, str(waiting(repaired, key)), 24, color=NEW, bold=True, anchor="mt")

    y = 486
    draw.line((70, y - 7, 588, y - 7), fill=LINE)
    label(70, y + 7, "Obsolete results marked ready", 16, color=MUTED)
    label(433, y + 1, str(checkpoint(archived, "old-completion-observed")["ready-results"]),
          24, color=OLD, bold=True, anchor="mt")
    if stage != "archived":
        label(543, y + 1, str(checkpoint(repaired, "old-completion-observed")["ready-results"]),
              24, color=NEW, bold=True, anchor="mt")

    label(658, 196, "What landed", 25, bold=True)
    label(658, 232, "First eligible frames on the shared transport", 16, color=MUTED)

    def burst(y, name, source, data, color, surface):
        statuses = data["finalized-statuses"]
        instances = data["instance-ids"]
        pane((658, y, 1110, y + 106), fill=surface, outline=surface, radius=11)
        label(675, y + 13, f'{name} · beat {data["beat"]:.2f}', 19, bold=True)
        label(1093, y + 17, source, 15, bold=True, color=color, anchor="rt")
        label(675, y + 45, f'{statuses["fired"]} fired and {statuses["missed"]} refused', 16, color=MUTED)
        label(675, y + 73, f'Instance IDs {instances[0]}–{instances[-1]}', 16, color=MUTED)

    burst(272, "Near burst", "Inline fallback", repaired["work"]["near"], BLUE, PAGE)
    if stage != "archived":
        burst(405, "Far burst", "Latest preparation", repaired["work"]["far"], NEW, NEW_LIGHT)

    compare = repaired["comparison"]
    if stage != "archived":
        label(44, 574, f'{compare["frames"]} frames and {compare["dmx-bytes"]:,} DMX bytes match inline exactly.',
              16, color=NEW, bold=True)
    label(44, 607, f'Archived {archived["tolglow"][:8]}  /  Repaired {repaired["tolglow"][:8]}',
          14, color=MUTED)
    return image


def main():
    directory = Path(__file__).parent
    archived, repaired = (read_report(directory / f"{mode}.json") for mode in ("archived", "repaired"))
    assert archived["comparison"]["dmx-equal"] and repaired["comparison"]["dmx-equal"]
    assert repaired["comparison"]["receipts-and-instances-equal"]
    image = render(archived, repaired)
    image.save(directory / "blocked-launch-preparation.png", optimize=True)
    frames = [render(archived, repaired, stage="archived"), render(archived, repaired, stage="repaired"), image]
    frames[0].save(directory / "blocked-launch-preparation.gif", save_all=True, append_images=frames[1:],
                   duration=[1850, 1650, 2500], loop=0, optimize=True, disposal=2)


if __name__ == "__main__":
    main()
