"""Draw release evidence from the two recorded JSON receipts."""

import json
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

HERE = Path(__file__).resolve().parent
BEFORE = json.loads((HERE / "baseline.json").read_text())
AFTER = json.loads((HERE / "candidate.json").read_text())
PACED = AFTER["scheduled-admission"]
PAUSED = PACED["before-release"]
COMMIT = PACED["after-release"]
RESTORE = PACED["backup-restore"]
ROW_COUNT = AFTER["manual-admissions"][-1]["input-rows"]

WIDTH, HEIGHT = 1440, 900
BG = "#111B29"
PANEL = "#182635"
EDGE = "#405569"
TEXT = "#F4F7FA"
MUTED = "#ADBDCD"
BLUE = "#76DEEF"
AMBER = "#FFD29A"
GREEN = "#A4F1CB"


def font(size, style="regular"):
    files = {
        "regular": "DejaVuSans.ttf",
        "bold": "DejaVuSans-Bold.ttf",
        "mono": "DejaVuSansMono.ttf",
    }
    return ImageFont.truetype(files[style], size)


def draw_receipt(focus=None):
    canvas = Image.new("RGB", (WIDTH, HEIGHT), BG)
    draw = ImageDraw.Draw(canvas)

    def write(x, y, value, size=20, style="regular", fill=TEXT, anchor="lt"):
        draw.text((x, y), str(value), font=font(size, style), fill=fill, anchor=anchor)

    def panel(x, y, w, h, key=None, accent=BLUE):
        active = key is not None and focus == key
        draw.rounded_rectangle((x, y, x + w, y + h), radius=17, fill=PANEL,
                               outline=accent if active else EDGE, width=4 if active else 1)

    def label(x, y, text, color=MUTED):
        write(x, y, text, 16, "mono", color)

    def frames_text(ids):
        return ", ".join(str(frame) for frame in ids)

    draw.rectangle((0, 0, WIDTH, 8), fill=BLUE)
    label(80, 56, "TOLGLOW  /  #969")
    write(78, 88, "Signal-track import", 54, "bold")
    write(80, 157, "Lighting frames kept publishing with the import caller paused.", 25, fill=MUTED)
    write(1360, 81, f"{ROW_COUNT:,}", 56, "bold", BLUE, "rt")
    write(1360, 148, "ROWS IN THE TEST BUNDLE", 16, "mono", MUTED, "rt")

    stages = {
        "owner-tick": "Lighting owner tick",
        "submit": "Submitting thread",
    }
    for x, key, heading, receipt, color in [
        (80, "before", "ARCHIVED  #944", BEFORE, AMBER),
        (732, "after", "CANDIDATE  #969", AFTER, BLUE),
    ]:
        panel(x, 219, 628, 113, key, color)
        captured = receipt["manual-admissions"][-1]["hash-calls"][0]
        label(x + 24, 241, heading, color)
        write(x + 24, 270, stages[captured["stage"]], 29, "bold")
        write(x + 604, 241, receipt["tolglow"][:8], 16, "mono", MUTED, "rt")
        write(x + 604, 304, "digest during manual admission", 17, fill=MUTED, anchor="rt")

    label(80, 370, "SCHEDULED CAPTURE  /  EVENT ORDER")
    for x, name, accent in [(80, "paused", AMBER), (514, "frames", BLUE), (948, "commit", GREEN)]:
        panel(x, 400, 412, 274, name, accent)

    label(104, 427, "DURING PREPARATION", AMBER)
    write(104, 465, "Caller paused", 30, "bold")
    write(104, 522, PAUSED["store-commit-count"], 50, "bold", AMBER)
    write(147, 541, "store commits", 25)
    write(104, 604, "Recording absent from the store", 20, fill=MUTED)

    label(538, 427, "WHILE THE CALLER WAITED", BLUE)
    write(538, 465, "Lighting progressed", 30, "bold")
    write(538, 523, f"{len(PAUSED['owner-frame-ids'])} owner frames", 25, "bold")
    label(538, 559, f"IDs  {frames_text(PAUSED['owner-frame-ids'])}")
    write(538, 593, f"{len(PAUSED['published-frame-ids'])} sink publications", 25, "bold")
    label(538, 629, f"IDs  {frames_text(PAUSED['published-frame-ids'])}")

    label(972, 427, "AFTER RELEASE", GREEN)
    write(972, 465, "Receipt accepted", 30, "bold")
    write(972, 522, len(COMMIT["owner-commits"]), 50, "bold", GREEN)
    write(1017, 541, "store commit", 25)
    write(972, 604, f"{COMMIT['stored-rows']:,} matching rows", 20, fill=MUTED)

    panel(80, 708, 1280, 86)
    label(104, 732, "FULL BACKUP RESTORE", GREEN)
    write(104, 757, f"Version {RESTORE['signal-format']} bundle matched after restore", 23, "bold")
    write(1336, 757, f"{RESTORE['restored-rows']:,} rows", 23, "bold", GREEN, "rt")

    write(80, 837, "Headless capture sink  /  Actual frame IDs and operation receipts", 17, fill=MUTED)
    write(1360, 837, f"Afterglow {AFTER['afterglow'][:8]}", 16, "mono", MUTED, "rt")
    return canvas


def main():
    assert BEFORE["manual-admissions"][-1]["hash-calls"][0]["stage"] == "owner-tick"
    assert AFTER["manual-admissions"][-1]["hash-calls"][0]["stage"] == "submit"
    assert PAUSED["caller-blocked?"] and PAUSED["store-empty?"] and PAUSED["store-commit-count"] == 0
    assert len(PAUSED["owner-frame-ids"]) >= 3 and len(PAUSED["published-frame-ids"]) >= 3
    assert len(COMMIT["owner-commits"]) == len(COMMIT["hash-calls"]) == 1
    assert COMMIT["receipt"]["status"] == "accepted" and COMMIT["stored-bundle-matches?"]
    assert RESTORE["bundle-matches?"] and RESTORE["restored-rows"] == ROW_COUNT
    draw_receipt().save(HERE / "signal-import.png", optimize=True)
    frames = [draw_receipt(focus).resize((1200, 750), Image.Resampling.LANCZOS).convert("P", palette=Image.Palette.ADAPTIVE)
              for focus in ["before", "after", "paused", "frames", "commit", None]]
    frames[0].save(HERE / "signal-import.gif", save_all=True, append_images=frames[1:], loop=0,
                   duration=[900, 900, 950, 1200, 1200, 1500], optimize=True)


if __name__ == "__main__":
    main()
