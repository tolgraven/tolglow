from pathlib import Path
import sys

from PIL import Image, ImageDraw, ImageFont

capture, output = map(Path, sys.argv[1:])
samples = [
    ("fresh-1.png", "Fresh Room"),
    ("saved-1.png", "Fresh Room with saved GLSL"),
    ("retained-1.png", "Same Room, same show, new epoch"),
    ("retained-1-cue.png", "Same Room after cue output changed"),
]
spacing, border = 18, 22
width, height = 480, 270
row = height + 54
canvas = Image.new("RGB", (2 * width + 2 * border + spacing, 2 * row + 2 * border), "#161616")
draw = ImageDraw.Draw(canvas)
title = ImageFont.load_default(size=22)
for index, (name, label) in enumerate(samples):
    x = border + (index % 2) * (width + spacing)
    y = border + (index // 2) * row
    draw.text((x, y), label, font=title, fill="#ffffff")
    with Image.open(capture / name) as image:
        if image.size != (width, height):
            raise ValueError(f"Unexpected size for {name}")
        canvas.paste(image.convert("RGB"), (x, y + 32))
canvas.save(output, optimize=True)
