"""Render the exact-line case from two captured owner receipts."""
import json
from pathlib import Path
import sys

from PIL import Image, ImageDraw, ImageFont

baseline_path, fixed_path, output_path = map(Path, sys.argv[1:])
documents = [json.loads(path.read_text()) for path in (baseline_path, fixed_path)]
cases = [next(case for case in record["cases"] if case["id"] == "on the bar line")
         for record in documents]
assert all(case["release-ms"] == 600 and case["refused"]["code"] == "human-held" for case in cases)
assert [case["posted"]["status"] for case in cases] == ["rejected", "accepted"]
assert cases[1]["outcome"]["status"] == "fired"
assert [f["ms"] for f in cases[0]["frames"]] == [f["ms"] for f in cases[1]["frames"]]

image = Image.new("RGB", (1140, 592), "#131c24")
draw = ImageDraw.Draw(image)
fonts = Path("/usr/share/fonts/truetype/dejavu")
white, muted, rule = "#f3f8fc", "#adbcc9", "#364651"
colors = ("#eeb789", "#86ded1")


def label(x, y, value, size=20, fill=white, face="Sans", anchor="lt"):
    font = ImageFont.truetype(fonts / f"DejaVu{face}.ttf", size)
    draw.text((x, y), value, font=font, fill=fill, anchor=anchor)


label(44, 41, "Performer hold on a fractional bar", 36, face="Sans-Bold")
label(44, 97, "Push gesture released at 600 ms  ·  5/7 beat per bar  ·  500/7 BPM", fill=muted)
for index, (record, case, color) in enumerate(zip(documents, cases, colors)):
    left = 44 + index * 537
    draw.rounded_rectangle((left, 151, left + 515, 290), radius=12, fill="#202c35")
    label(left + 20, 170, ("MASTER BASELINE", "FIXED CANDIDATE")[index], 15, color, "Sans-Bold")
    label(left + 495, 170, f"{record['tolglow'][:8]} / {record['afterglow'][:8]}",
          14, muted, "SansMono", "rt")
    end = next(frame["ms"] for frame in case["frames"] if not frame["holds"])
    assert end in (1200, 1800)
    label(left + 20, 203, f"Hold ends at {end:,} ms", 24, face="Sans-Bold")
    verdict = ("rejected as human-held" if case["posted"]["status"] == "rejected"
               else "accepted and fired")
    label(left + 20, 247, f"Agent write for 1,200 ms {verdict}", 17, muted)

label(44, 327, "Captured ArtDmx dimmer byte", 22, face="Sans-Bold")
label(1096, 330, "Universe 1  ·  Channel 1", 16, muted, anchor="rt")
for index, frame in enumerate(cases[0]["frames"]):
    label(305 + 199 * index, 375, f"{frame['ms']:,} ms", 17, muted, anchor="mt")

for row, (case, color) in enumerate(zip(cases, colors)):
    y = 405 + 58 * row
    label(44, y + 13, ("Baseline", "Fixed")[row], 19, color, "Sans-Bold")
    for index, frame in enumerate(case["frames"]):
        x = 216 + 199 * index
        draw.rounded_rectangle((x, y, x + 179, y + 45), 7, fill="#202c35")
        label(x + 13, y + 10, str(frame["dimmer"]), 20, face="SansMono")
        draw.rounded_rectangle((x + 72, y + 19, x + 163, y + 26), 3, fill=rule)
        extent = round(91 * frame["dimmer"] / 255)
        draw.rounded_rectangle((x + 72, y + 19, x + 72 + extent, y + 26), 3, fill=color)

label(44, 543, "Each value comes from the packet captured on that owner tick.", 16, muted)
image.save(output_path, optimize=True)
