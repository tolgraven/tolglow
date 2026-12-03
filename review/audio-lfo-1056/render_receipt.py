#!/usr/bin/env python3
"""Draw the recorded packet values from replay.sh. Requires Pillow and DejaVu Sans."""
import re
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

HERE = Path(__file__).resolve().parent
PATTERN = re.compile(r"TOL1056_PACKET (\w+) (\d+) (\d+) (\w+) (\d+) (\d+) (\d+)")


def load(name):
    return {
        arm: dict(held=int(held), resumed=int(resumed), status=status, commits=int(commits),
                  fresh_start=int(fresh_start), seq=int(seq))
        for arm, held, resumed, status, commits, fresh_start, seq in PATTERN.findall((HERE / name).read_text())
    }


BASELINE = load("baseline.log")
CORRECTED = load("corrected.log")
FONT_DIR = Path("/usr/share/fonts/truetype/dejavu")
INK = "#172b37"
SUBTLE = "#435968"
PAPER = "#f2f7f8"


def font(size, bold=False):
    return ImageFont.truetype(str(FONT_DIR / ("DejaVuSans-Bold.ttf" if bold else "DejaVuSans.ttf")), size)


def frame(heading, field, footnote):
    canvas = Image.new("RGB", (1060, 545), PAPER)
    draw = ImageDraw.Draw(canvas)
    draw.text((49, 36), "Audio LFO band round trip", font=font(37, True), fill=INK)
    draw.text((51, 91), "Paused transport  ·  full → bass → full  ·  Universe 1, dimmer channel 1",
              font=font(19), fill=SUBTLE)
    draw.rounded_rectangle((47, 134, 1013, 464), 19, fill="#ffffff", outline="#d1e0e5", width=2)
    draw.text((72, 152), heading, font=font(25, True), fill=INK)
    arms = [
        ("Unchanged master, control", BASELINE["control"][field], "#587681"),
        ("Unchanged master, old window", BASELINE["delayed"][field], "#aa4940"),
        ("Corrected, old window", CORRECTED["delayed"][field], "#136b61"),
    ]
    begin, width = 391, 520
    for (label, level, color), y in zip(arms, (223, 291, 359)):
        draw.text((72, y + 4), label, font=font(18), fill=INK)
        draw.rounded_rectangle((begin, y, begin + width, y + 29), 8, fill="#e5eef0")
        draw.rounded_rectangle((begin, y, begin + round(width * level / 255), y + 29), 8, fill=color)
        draw.text((930, y), str(level), font=font(23, True), fill=INK)
    draw.text((391, 412), "0", font=font(15), fill=SUBTLE)
    draw.text((685, 412), "DMX byte", font=font(15), fill=SUBTLE)
    draw.text((888, 412), "255", font=font(15), fill=SUBTLE)
    draw.text((49, 485), footnote, font=font(17), fill=SUBTLE)
    return canvas


held = frame("Transport paused at beat 9", "held", "All three arms hold their original dimmer value while the transport is paused.")
resume = frame("One beat after resuming", "resumed", "The corrected owner discards the delayed window and continues the existing morph.")
fresh = frame("Fresh window arrives", "fresh_start", "The corrected owner takes fresh sequence 1. Its morph starts at the current dimmer value.")
resume.save(HERE / "packet-still.png", optimize=True)
held.save(HERE / "packet-replay.gif", save_all=True, append_images=[resume, fresh],
          duration=[1550, 2450, 2500], loop=0, optimize=True)
