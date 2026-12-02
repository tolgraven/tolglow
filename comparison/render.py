#!/usr/bin/env python3
"""Render the two capture receipts as a PNG and an animated GIF."""

import argparse
import json
import os
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

PAGE = "#F2F4F7"
CARD = "#FFFFFF"
INK = "#162333"
SECONDARY = "#425268"
GRID = "#DDE3EA"
NEUTRAL = "#365370"
ARCHIVED = "#A93C27"
ARCHIVED_LIGHT = "#FCECE8"
REPAIRED = "#146447"
REPAIRED_LIGHT = "#E8F4EE"
FONT_PATH = Path(os.environ.get("TOL944_FONT_DIR", "/usr/share/fonts/truetype/dejavu"))


def font(size, bold=False):
    return ImageFont.truetype(str(FONT_PATH / ("DejaVuSans-Bold.ttf" if bold else "DejaVuSans.ttf")), size)


def read(path):
    with path.open() as stream:
        return json.load(stream)


def accepted(result):
    receipts = result["same-beat"]["replayed-receipts"]
    return f"{sum(row['status'] == 'accepted' for row in receipts)}/{len(receipts)} writes accepted"


def rounded(draw, bounds, fill, *, outline=None, radius=12):
    draw.rounded_rectangle(bounds, radius=radius, fill=fill, outline=outline, width=1)


def render(archived, repaired, *, show_repaired=True, focus=None):
    image = Image.new("RGB", (1180, 624), PAGE)
    draw = ImageDraw.Draw(image)

    def label(x, y, value, size=17, *, color=INK, bold=False, anchor="lt"):
        draw.text((x, y), value, fill=color, font=font(size, bold), anchor=anchor)

    label(44, 35, "TOLGLOW  /  PR #944", 15, color=NEUTRAL, bold=True)
    label(44, 66, "Signal tracks after recovery", 44, bold=True)
    label(44, 123, "Capture-only rehearsal and recorder checks", 19, color=SECONDARY)

    rounded(draw, (44, 166, 632, 526), CARD, outline=GRID, radius=18)
    rounded(draw, (650, 166, 1136, 526), CARD, outline=GRID, radius=18)
    label(70, 193, "Two writes on one beat", 25, bold=True)
    label(70, 232, "DMX byte · frame 5 · universe 1 · channel 301", 16, color=SECONDARY)
    label(676, 193, "Duplicate recorder attachment", 24, bold=True)
    label(676, 232, "Three writes accepted by the show owner", 16, color=SECONDARY)

    x0, x1 = 254, 591
    for tick in (0, 255):
        x = x0 + round((x1 - x0) * tick / 255)
        draw.line((x, 276, x, 485), fill=GRID, width=1)
        label(x, 497, str(tick), 13, color=SECONDARY, anchor="mt")

    def bar(y, name, subtitle, value, color):
        label(70, y - 9, name, 17, color=color, bold=True)
        if subtitle:
            label(70, y + 15, subtitle, 14, color=SECONDARY)
        rounded(draw, (x0, y - 9, x1, y + 12), PAGE, radius=5)
        end = x0 + round((x1 - x0) * value / 255)
        if value:
            rounded(draw, (x0, y - 9, end, y + 12), color, radius=5)
        label(end + 9, y + 2, str(value), 16, color=color, bold=True, anchor="lm")

    archived_channel = archived["same-beat"]["reference-channel"]
    repaired_channel = repaired["same-beat"]["reference-channel"]
    source_beat = repaired["same-beat"]["recorded-rows"][0][0]
    bar(302, "Original take", f"Both writes at beat {source_beat:g}", archived_channel["recorded"], NEUTRAL)
    bar(375, "Archived replay", accepted(archived), archived_channel["replayed"], ARCHIVED)
    if show_repaired:
        if focus == "repaired":
            rounded(draw, (58, 419, 617, 476), REPAIRED_LIGHT, radius=11)
        bar(449, "Repaired replay", accepted(repaired), repaired_channel["replayed"], REPAIRED)

    columns = (915, 989, 1063)
    requested = [item["value"] for item in repaired["duplicate-attachment"]["duplicate-handle"]["writes"]]
    for x, value in zip(columns, requested):
        label(x, 278, f"{value:g}", 17, color=SECONDARY, anchor="mt")

    def recorder(y, name, result, color, background):
        recorded = result["duplicate-attachment"]["duplicate-handle"]
        values = [row[2] for row in recorded["original-rows"]]
        label(676, y + 1, name, 17, color=color, bold=True)
        for x, value in zip(columns, requested):
            retained = value in values
            rounded(draw, (x - 23, y - 8, x + 23, y + 27),
                    background if retained else PAGE, outline=color if retained else GRID, radius=7)
            label(x, y + 10, "✓" if retained else "–", 18, color=color if retained else SECONDARY,
                  bold=True, anchor="mm")
        if recorded["duplicate-rejection"]:
            tagline = "Duplicate attachment rejected"
        else:
            tagline = "Duplicate handle finished empty"
        label(676, y + 42, f"{len(values)}/{len(requested)} rows retained · {tagline}",
              14, color=SECONDARY)

    recorder(321, "Archived", archived, ARCHIVED, ARCHIVED_LIGHT)
    if show_repaired:
        if focus == "repaired":
            rounded(draw, (665, 406, 1121, 494), REPAIRED_LIGHT, radius=11)
        recorder(422, "Repaired", repaired, REPAIRED, REPAIRED_LIGHT)

    if show_repaired:
        packet_count = repaired["same-beat"]["capture-packet-count"]
        label(44, 550, f"Repaired replay matched all {packet_count} captured DMX payloads byte for byte.", 15,
              color=REPAIRED, bold=True)
    label(44, 582, f"Archived {archived['tolglow'][:8]}  /  Repaired {repaired['tolglow'][:8]}", 14, color=SECONDARY)
    return image


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--directory", type=Path, default=Path(__file__).parent)
    args = parser.parse_args()
    directory = args.directory
    archived, repaired = (read(directory / f"{mode}.json") for mode in ("archived", "repaired"))
    assert archived["same-beat"]["reference-channel"]["recorded"] == repaired["same-beat"]["reference-channel"]["recorded"]
    assert repaired["same-beat"]["all-captured-payloads-match?"]
    assert repaired["duplicate-attachment"]["capture-payloads-match?"]

    comparison = render(archived, repaired)
    comparison.save(directory / "signal-track-recovery.png", optimize=True)

    frames = [
        render(archived, repaired, show_repaired=False),
        render(archived, repaired, focus="repaired"),
        comparison,
    ]
    frames[0].save(directory / "signal-track-recovery.gif", save_all=True, append_images=frames[1:],
                   duration=[1850, 1650, 2250], loop=0, optimize=True, disposal=2)


if __name__ == "__main__":
    main()
