"""Render the two measured owner replay JSON files as a timing diagram."""

import json
from pathlib import Path
import sys

from PIL import Image, ImageDraw, ImageFont


directory = Path(sys.argv[1])
baseline = json.loads((directory / "baseline.json").read_text())
candidate = json.loads((directory / "candidate.json").read_text())
image = Image.new("RGB", (1440, 1010), "#edf2f2")
draw = ImageDraw.Draw(image)
ink = "#162932"
muted = "#526774"
line = "#d7e1e4"
orange = "#ac4b25"
teal = "#006c65"
purple = "#6357a0"


def font(size, bold=False):
    weight = "-Bold" if bold else ""
    return ImageFont.truetype(f"/usr/share/fonts/truetype/dejavu/DejaVuSans{weight}.ttf", size)


def text(x, y, message, size=20, color=ink, *, bold=False, anchor="la"):
    draw.text((x, y), message, fill=color, font=font(size, bold), anchor=anchor)


def box(x1, y1, x2, y2, fill="#ffffff", radius=14):
    draw.rounded_rectangle((x1, y1, x2, y2), radius=radius, fill=fill)


def row(run, flow):
    return next(item for item in run["flows"] if item["flow"] == flow)


def sample(flow, beat):
    return next(item for item in flow["samples"] if item["beat"] == beat)


def due(item):
    return "None queued" if item is None else f'Beat {item["due-beat"]:g}'


def status(item):
    code = item.get("code")
    return item["status"].capitalize() if not code else f'{item["status"].capitalize()} · {code}'


base_move = row(baseline, "move")
fixed_move = row(candidate, "move")
fixed_post = row(candidate, "post")
operator = fixed_move["operator"]
due_at = fixed_move["attempt"]["requested-due-beat"]
hold_end = operator["hold-end"]


def before_expiry(flow):
    return [(p["beat"], p["artdmx"]["dimmer-byte"]) for p in flow["samples"] if p["beat"] < hold_end]


for flow in ("post", "move"):
    if before_expiry(row(baseline, flow)) != before_expiry(row(candidate, flow)):
        raise ValueError(f"ArtDMX traces diverge before the hold expires in the {flow} replay")


text(56, 36, "Performer holds block an early agent stop", 44, bold=True)
text(57, 102, "Deterministic show-owner replay  ·  120 BPM  ·  In-memory ArtDMX  ·  0 physical devices", 22, muted)

x0, x1 = 278, 1336


def x(beat):
    return x0 + (x1 - x0) * beat / 29


box(55, 152, 1385, 391)
text(81, 170, "Operator timeline", 24, bold=True)
text(81, 223, "Accent gesture", 20, muted)
text(81, 269, "Level ramp", 20, muted)
text(81, 314, "Transport beat", 20, muted)
for beat in [0, 4, 8, 12, 16, 20, 24, 28]:
    draw.line((x(beat), 210, x(beat), 328), fill=line, width=1)
    text(x(beat), 334, str(beat), 18, muted, anchor="ma")
draw.line((x(due_at), 210, x(due_at), 328), fill=orange, width=2)
draw.line((x(hold_end), 210, x(hold_end), 328), fill=teal, width=2)
box(x(operator["begin-beat"]), 224, x(operator["lift-beat"]), 248, purple, 6)
text(x(5.3), 222, "Touch at 1 · lift at 5", 18, purple)
box(x(operator["ramp-start"]), 270, x(operator["ramp-end"]), 294, teal, 6)
box(x(operator["ramp-end"]), 270, x(hold_end), 294, "#d6ebe8", 6)
text(x(5.5), 270, "Operator ramps Level from 0 to full", 17, "#ffffff", bold=True)
text(x(25.9), 270, "Grace", 17, teal, bold=True, anchor="ma")
text(x(due_at), 358, "Requested stop", 17, orange, bold=True, anchor="ma")
text(x(hold_end), 358, "Hold expires", 17, teal, bold=True, anchor="ma")

box(55, 413, 1385, 685)
text(81, 430, "Show-owner receipts", 24, bold=True)
text(434, 474, f'Baseline · {baseline["tolglow"][:8]}', 19, orange, bold=True)
text(902, 474, f'Candidate · {candidate["tolglow"][:8]}', 19, teal, bold=True)
for y, label, get in [
    (515, "Post a stop due at 12", lambda run: status(row(run, "post")["attempt"]["receipt"])),
    (557, "Move from 28 to 12", lambda run: status(row(run, "move")["attempt"]["receipt"])),
    (599, "Queued after move", lambda run: due(row(run, "move")["attempt"]["pending-after"])),
    (641, "Moved event outcome", lambda run: (
        "Canceled at 12 · human-held"
        if sample(row(run, "move"), 12)["agent-event"].get("status") == "cancelled"
        else "Fired at its original beat 28"
    )),
]:
    if y >= 557:
        draw.line((82, y - 7, 1355, y - 7), fill=line, width=1)
    text(82, y, label, 20, muted)
    text(434, y, get(baseline), 20)
    text(902, y, get(candidate), 20, bold=y in (515, 557, 599))

box(55, 707, 1385, 964)
text(81, 724, "Captured dimmer bytes after the move attempt", 24, bold=True)
left, top, right, bottom = 273, 781, 1336, 902


def y(value):
    return bottom - (bottom - top) * value / 255


for value in [0, 102, 255]:
    draw.line((left, y(value), right, y(value)), fill=line, width=1)
    text(left - 13, y(value), str(value), 17, muted, anchor="rm")
for beat in [4, 8, 12, 16, 20, 24, 28]:
    text(x(beat), 910, str(beat), 17, muted, anchor="ma")
    draw.line((x(beat), top, x(beat), bottom), fill=line, width=1)
for flow, color, width in [(base_move, orange, 7), (fixed_move, teal, 3)]:
    coordinates = [(x(point["beat"]), y(point["artdmx"]["dimmer-byte"])) for point in flow["samples"]]
    draw.line(coordinates, fill=color, width=width, joint="curve")
    for a, b in coordinates:
        draw.ellipse((a - width, b - width, a + width, b + width), fill=color)

text(81, 778, "ArtDMX byte", 17, muted)
text(81, 814, "Baseline", 17, orange, bold=True)
text(81, 844, "Candidate", 17, teal, bold=True)
measured = sample(fixed_move, due_at)["artdmx"]["dimmer-byte"]
text(x(due_at) + 14, y(measured) - 52, f"{measured} in both runs", 17, ink, bold=True)
text(57, 975, f'Afterglow {candidate["afterglow"][:8]}  ·  Scripted Push-source gesture  ·  Lines connect sampled ArtDMX bytes', 17, muted)

image.save(directory / "performer-hold-admission.png", optimize=True)

frames = []


def annotate(number, label, accent, *, rows=(), beat=None, byte=None):
    frame = image.copy()
    marks = ImageDraw.Draw(frame)
    marks.rounded_rectangle((557, 163, 1359, 202), radius=8, fill="#eef4f3")
    marks.text((573, 182), f"{number}/5   {label}", font=font(18, True), fill=accent, anchor="lm")
    for top, bottom in rows:
        marks.rounded_rectangle((72, top, 1366, bottom), radius=7, outline=accent, width=3)
    if beat is not None:
        xpos = x(beat)
        marks.ellipse((xpos - 7, 318, xpos + 7, 332), fill=accent)
        if byte is not None:
            ypos = y(byte)
            marks.ellipse((xpos - 11, ypos - 11, xpos + 11, ypos + 11), outline=accent, width=3)
    frames.append(frame.resize((1080, 758), Image.Resampling.LANCZOS))


annotate(1, f'Beat {operator["begin-beat"]:g}  ·  Operator touches Accent', purple, beat=operator["begin-beat"])
annotate(2, f'Beat {fixed_post["attempt"]["beat"]:g}  ·  Candidate refuses a new stop due at {due_at:g}',
         teal, rows=[(507, 549)], beat=fixed_post["attempt"]["beat"])
annotate(3, f'Beat {fixed_move["attempt"]["beat"]:g}  ·  Move refused, event stays at beat {hold_end:g}',
         teal, rows=[(549, 633)], beat=fixed_move["attempt"]["beat"])
annotate(4, f'Beat {due_at:g}  ·  Both runs preserve the ramp at byte {measured:g}',
         orange, beat=due_at, byte=measured)
last_byte = sample(fixed_move, hold_end)["artdmx"]["dimmer-byte"]
annotate(5, f'Beat {hold_end:g}  ·  Retained stop fires, dimmer drops to byte {last_byte:g}',
         teal, rows=[(633, 675)], beat=hold_end, byte=last_byte)
frames[0].save(directory / "performer-hold-admission.gif", save_all=True,
               append_images=frames[1:], duration=[1000, 1400, 1400, 1350, 1950],
               loop=0, optimize=True)
