"""Render the recorded aggregate test output without a terminal or product UI."""
import json
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

ROOT = Path(__file__).resolve().parent
receipt = json.loads((ROOT / "redacted-receipts.json").read_text())
R = receipt["runs"]
M = receipt["metadata"]
W, H = 1280, 810
BG = "#0e1c1c"
PANEL = "#182b2a"
OUTLINE = "#2f4947"
TEXT = "#e4efed"
MUTED = "#9cb8b3"
GOOD = "#86d8a8"
ERROR = "#ffd198"
FONT_ROOT = Path("/usr/share/fonts/truetype/dejavu")


def font(size, style="Sans"):
    return ImageFont.truetype(str(FONT_ROOT / f"DejaVu{style}.ttf"), size)


def fresh():
    canvas = Image.new("RGB", (W, H), BG)
    return canvas, ImageDraw.Draw(canvas)


def draw_header(pen, title):
    pen.text((53, 47), title, font=font(43, "Sans-Bold"), fill=TEXT)
    pen.text((56, 105), f"Redacted test output  /  OpenJDK {M['java']}  /  Synthetic JVM homes",
             font=font(24), fill=MUTED)


def footer(pen):
    pin = f"Baseline {M['baseline']}   /   Draft {M['draft']}   /   Afterglow {M['afterglow']}"
    pen.text((56, 762), pin, font=font(19, "SansMono"), fill=MUTED)


def card(pen, run, y, height=178, detail=False):
    x = 54
    w = W - 2 * x
    accent = GOOD if run["result"] == "PASSED" else ERROR
    pen.rounded_rectangle((x, y, x + w, y + height), radius=17, fill=PANEL, outline=OUTLINE, width=2)
    pen.rounded_rectangle((x + 19, y + 22, x + 23, y + height - 22), radius=2, fill=accent)
    title_size = 33 if detail else 24
    text_size = 24 if detail else 20
    pen.text((x + 44, y + 16), run["name"], font=font(title_size, "Sans-Bold"), fill=TEXT)
    tag_font = font(21 if detail else 17, "SansMono-Bold")
    tag_x = x + w - 28 - pen.textlength(run["result"], font=tag_font)
    pen.text((tag_x, y + 23), run["result"], font=tag_font, fill=accent)
    pen.text((x + 44, y + (62 if detail else 49)), run["context"], font=font(23 if detail else 18), fill=MUTED)
    for index, line in enumerate(run["output"]):
        pen.text((x + 44, y + (118 if detail else 83) + index * (45 if detail else 22)),
                 line, font=font(text_size, "SansMono"), fill=TEXT)


still, pen = fresh()
draw_header(pen, "Agent observation credential isolation")
for i, receipt_run in enumerate(R):
    card(pen, receipt_run, y=151 + 196 * i)
footer(pen)
still.save(ROOT / "credential-isolation-test-output.png")

replay = []
for i, receipt_run in enumerate(R):
    canvas, pen = fresh()
    draw_header(pen, "Agent observation credential isolation")
    pen.text((55, 190), f"Recorded run {i + 1} of {len(R)}", font=font(24, "Sans-Bold"), fill=MUTED)
    card(pen, receipt_run, y=250, height=370, detail=True)
    for step in range(len(R)):
        x = 56 + step * 62
        pen.rounded_rectangle((x, 675, x + 50, 681), radius=3, fill=GOOD if step == i else OUTLINE)
    footer(pen)
    replay.append(canvas.quantize(colors=128))
replay[0].save(ROOT / "credential-isolation-test-replay.gif", save_all=True, append_images=replay[1:],
               optimize=True, duration=[1650, 1950, 1950], loop=0, disposal=2)
