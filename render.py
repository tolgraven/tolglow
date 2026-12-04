"""Arrange two actual Wayang captures in a fixed-width comparison and replay."""

import sys
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

before_dir, after_dir, out = [Path(arg) for arg in sys.argv[1:]]
out.mkdir(parents=True, exist_ok=True)
fonts = Path("/usr/share/fonts/truetype/dejavu")
background = "#111823"
text = "#F1F5F8"
muted = "#A4B3C2"


def font(size, face="DejaVuSans"):
    return ImageFont.truetype(str(fonts / f"{face}.ttf"), size)


def page(title, subtitle, panels):
    canvas = Image.new("RGB", (1008, 500), background)
    draw = ImageDraw.Draw(canvas)
    draw.text((24, 18), title, font=font(31), fill=text)
    draw.text((25, 61), subtitle, font=font(16), fill=muted)
    for row, (label, path, accent) in enumerate(panels):
        y = 104 + row * 198
        draw.text((24, y), label, font=font(16, "DejaVuSans-Bold"), fill=accent)
        with Image.open(path) as capture:
            assert capture.size == (960, 160)
            canvas.paste(capture.convert("RGB"), (24, y + 25))
    return canvas


def capture(folder, name, sample="tiny-negative"):
    return folder / f"{name}-{sample}-native-push2.png"


page(
    "Native Push 2 vector takeover",
    "The show commits X = −1.234e−7 on the same continuous control",
    [
        ("BEFORE · SIGNED ROUNDED ZERO", capture(before_dir, "continuous"), "#FFC08B"),
        ("AFTER · COMPACT SIGNED READOUT", capture(after_dir, "continuous"), "#90DCC1"),
    ],
).save(out / "native-vector-precision.png", optimize=True)

before = page(
    "Before the readout correction",
    "Both committed X values are −1.234e−7",
    [
        ("CONTINUOUS OFFSET", capture(before_dir, "continuous"), "#FFC08B"),
        ("SEARCHLIGHT DRIFT · 16-BIT DESTINATION", capture(before_dir, "showcase-aim"), "#FFC08B"),
    ],
)
after = page(
    "After the readout correction",
    "The same committed values reach the native panel",
    [
        ("CONTINUOUS OFFSET", capture(after_dir, "continuous"), "#90DCC1"),
        ("SEARCHLIGHT DRIFT · 16-BIT DESTINATION", capture(after_dir, "showcase-aim"), "#90DCC1"),
    ],
)

page(
    "Large native Push 2 values",
    "The same committed X = −Double.MAX_VALUE reaches both panels",
    [
        ("BEFORE · TRUNCATED INTEGER PREFIX", capture(before_dir, "large-negative", "large-negative"), "#FFC08B"),
        ("AFTER · COMPLETE EXPONENT", capture(after_dir, "large-negative", "large-negative"), "#90DCC1"),
    ],
).save(out / "native-vector-wide-precision.png", optimize=True)


def wide(title, folder, accent):
    return page(
        title,
        "X is set to each signed limit of the finite double range",
        [
            ("NEGATIVE MAXIMUM", capture(folder, "large-negative", "large-negative"), accent),
            ("POSITIVE MAXIMUM", capture(folder, "large-positive", "large-positive"), accent),
        ],
    )


before.save(
    out / "native-vector-precision.gif",
    save_all=True,
    append_images=[after, wide("Before · truncated value prefixes", before_dir, "#FFC08B"),
                   wide("After · complete exponents", after_dir, "#90DCC1")],
    duration=[1800, 2200, 1800, 2200],
    loop=0,
)
