#!/usr/bin/env python3
"""Arrange Chromium timeline crops and write a live-capture GIF, using measured JSON."""
import argparse
import json
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("directory", type=Path, help="directory with the three browser capture runs")
parser.add_argument("--only", choices=("still", "gif"))
parser.add_argument("--regular", default="/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf")
parser.add_argument("--bold", default="/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf")
args = parser.parse_args()
root = args.directory
margin = 22
canvas_width = 1296
background = "#101411"
ink = "#f4f4ec"
muted = "#b9c3b2"
accent = "#d7bd77"

def font(size, bold=False):
    return ImageFont.truetype(args.bold if bold else args.regular, size)

def measurements(run, frame):
    report = json.loads((root / run / "report.json").read_text())
    return next(sample for sample in report["frames"] if sample["name"] == frame)

def level(value):
    return f"{100 * value:.2f}%"

def crop_sample(run, frame):
    with Image.open(root / run / f"{frame}.png") as original:
        # Keep the real timeline toolbar and Events lane together at native scale.
        return original.convert("RGB").crop((0, 0, original.width, 98))

def paint_section(image, top, run, frame, heading, body):
    draw = ImageDraw.Draw(image)
    draw.text((margin, top), heading, font=font(18, True), fill=ink)
    draw.text((canvas_width - margin, top + 2), body, anchor="ra", font=font(15), fill=accent)
    image.paste(crop_sample(run, frame), (margin, top + 30))

def comparison():
    samples = [
        ("baseline-linear", "stopped-detail", "Previous Studio · Linear"),
        ("fixed-linear", "stopped-detail", "Updated Studio · Linear"),
        ("fixed-ease-in", "stopped-detail", "Updated Studio · Ease-in"),
        ("fixed-linear", "stopped-wide", "Updated Studio · Linear, zoomed out"),
    ]
    still = Image.new("RGB", (canvas_width, 642), background)
    draw = ImageDraw.Draw(still)
    draw.text((margin, 16), "Cancelled ramps in Perform", font=font(30, True), fill=ink)
    draw.text((margin, 57), "Eight-beat dimmer ramp from beat 4 · stopped at beat 6", font=font(17), fill=muted)
    for row, (run, frame, heading) in enumerate(samples):
        sample = measurements(run, frame)
        graph_end = 1 - sample["browser"]["outline"]["last"]["y"]
        dmx_end = sample["owner"]["dmx-u16"] / 65535
        text = f"Graph {level(graph_end)}   ·   Captured dimmer {level(dmx_end)}"
        paint_section(still, 92 + row * 137, run, frame, heading, text)
    still.save(root / "cancelled-ramp.png", optimize=True)

def playback():
    names = [f"running-{step}" for step in range(1, 5)] + ["stopped-at-beat-6", "stopped-detail", "stopped-wide"]
    frames = []
    for frame in names:
        sample = measurements("fixed-linear", frame)
        owner = sample["owner"]
        is_running = frame.startswith("running")
        label = "Playing" if is_running else "Cancelled"
        if frame == "stopped-wide":
            label = "Zoomed out · 44 px tap target"
        text = f"Beat {owner['beat']:.2f}   ·   Captured dimmer {level(owner['dmx-u16'] / 65535)}"
        image = Image.new("RGB", (canvas_width, 194), background)
        ImageDraw.Draw(image).text((margin, 13), "Linear ramp · Stop at one-quarter", font=font(26, True), fill=ink)
        paint_section(image, 54, "fixed-linear", frame, label, text)
        frames.append(image.resize((1080, 162), Image.Resampling.LANCZOS).convert("P", palette=Image.Palette.ADAPTIVE, colors=96))
    frames[0].save(root / "cancelled-ramp-playback.gif", save_all=True, append_images=frames[1:],
                  duration=[320, 250, 250, 520, 800, 700, 1250], loop=0, optimize=True, disposal=2)

if args.only != "gif":
    comparison()
if args.only != "still":
    playback()
