import json
from pathlib import Path
import sys
from PIL import Image, ImageDraw, ImageFont

source = Path(sys.argv[1])
receipt = json.loads((source / "receipt.json").read_text())
observed = next(row for row in receipt["devices"] if row["device"] == "push-2")
assert observed["undo-light-packets"] == [[0xB0, 0x77, 0x7F], [0xB0, 0x77, 0x00]]
phases = [
    "Launch the cue",
    "Turn the level encoder",
    "Undo the level edit",
    "Shift + Undo redoes the only branch",
    "Undo to the shared step",
    "Turn the encoder to create another branch",
    "Undo to the fork",
    "Shift + Undo asks you to choose",
    "Apply the original branch in Studio",
    "The Undo LED returns to idle",
]
colors = dict(background="#11161e", text="#eff4f9", subdued="#b7c5d3", accent="#89d7dd", rail="#375265", prompt="#f5cb77")
def font(name, size):
    return ImageFont.truetype(f"/usr/share/fonts/truetype/dejavu/{name}.ttf", size)
font_heading = font("DejaVuSans-Bold", 27)
font_label = font("DejaVuSans", 18)
font_small = font("DejaVuSans", 16)
font_bytes = font("DejaVuSansMono", 15)


def packet_text(packets):
    return "  /  ".join(" ".join(f"{byte:02X}" for byte in packet) for packet in packets)


def render(index, row):
    frame = Image.new("RGB", (1008, 356), colors["background"])
    draw = ImageDraw.Draw(frame)
    number = row["dimmer"]
    draw.text((24, 19), "Push 2 history replay", font=font_small, fill=colors["accent"])
    draw.text((24, 44), phases[index], font=font_heading, fill=colors["text"])
    captured = Image.open(source / f"frame-{index:02}.png").convert("RGB")
    assert captured.size == (960, 160)
    frame.paste(captured, (24, 91))
    draw.rectangle((23, 90, 984, 251), outline="#415264", width=1)
    if index < 8:
        event_label = "MIDI input"
        event = packet_text(row["input"])
    elif index == 8:
        event_label = "Studio command"
        event = "history/select → accepted"
    else:
        event_label = "Undo LED off packet"
        event = packet_text([observed["undo-light-packets"][1]])
    draw.text((24, 272), event_label, font=font_small, fill=colors["subdued"])
    draw.text((24, 303), event, font=font_bytes, fill=colors["text"])
    if index == 7:
        on = packet_text([observed["undo-light-packets"][0]])
        draw.text((24, 328), f"Undo LED on {on}     No history command sent", font=font_bytes, fill=colors["prompt"])
    draw.text((729, 268), f"DMX dimmer {number}/255", font=font_label, fill=colors["text"])
    draw.rounded_rectangle((729, 308, 980, 322), radius=7, fill=colors["rail"])
    draw.rounded_rectangle((729, 308, 729 + round(251 * number / 255), 322), radius=7, fill=colors["accent"])
    return frame


frames = [render(index, row) for index, row in enumerate(observed["observations"])]
frames.append(render(9, observed["observations"][-1]))
intervals = [650, 700, 850, 800, 650, 850, 800, 1350, 1170, 850]
frames[7].save(source / "redo-fork-annotated.png", optimize=True)
frames[0].save(source / "push-history-replay.gif", save_all=True, append_images=frames[1:], duration=intervals,
               loop=0, disposal=2, optimize=True)
