"""Arrange unmodified 960 × 160 Wayang and browser PNG captures."""

from pathlib import Path
import sys

from PIL import Image, ImageDraw, ImageFont

captures, output = map(Path, sys.argv[1:])
output.mkdir(parents=True, exist_ok=True)


def font(size, bold=False):
    return ImageFont.truetype("DejaVuSans-Bold.ttf" if bold else "DejaVuSans.ttf", size)


def sheet(step, heading, receipt):
    image = Image.new("RGB", (1008, 500), "#111823")
    draw = ImageDraw.Draw(image)
    draw.text((24, 18), heading, font=font(30, True), fill="#f1f5f8")
    draw.text((25, 61), receipt, font=font(16), fill="#a4b3c2")
    for y, device, label in [(104, "push-2", "Push 2 · Wayang"), (302, "push-3", "Push 3 · Tethered browser")]:
        draw.text((24, y), label, font=font(16, True), fill="#90dcc1")
        with Image.open(captures / f"{device}-{step}.png") as frame:
            assert frame.size == (960, 160)
            image.paste(frame.convert("RGB"), (24, y + 25))
    return image


width = sheet("width-open", "Choose pulse width", "The show has a half-beat period and 25% pulse width.")
width_staged = sheet("width-staged", "Stage 8 beats and 33⅓% width", "The owner still reports a half-beat period and 25% pulse width.")
slope = sheet("slope-open", "Switch to edge slope", "Width Apply commits 8 beats and 33⅓%; the edge slope is still 0%.")
slope_staged = sheet("slope-staged", "Stage 1 beat and 66⅔% slope", "The show still reports 8 beats and 0% edge slope.")
applied = sheet("slope-applied", "Apply and reopen", "The owner now has a one-beat period, 33⅓% pulse width and 66⅔% edge slope.")
width_staged.save(output / "push-shape-width.png", optimize=True)
slope_staged.save(output / "push-shape-slope.png", optimize=True)
width.save(output / "push-shape-picker.gif", save_all=True, append_images=[width_staged, slope, slope_staged, applied],
           duration=[1400, 2200, 1700, 2200, 2200], loop=0, optimize=True)
