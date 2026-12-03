from collections import defaultdict
from pathlib import Path
import csv
import math
import sys

from PIL import Image, ImageDraw, ImageFont


C = {
    "paper": "#f7f5ef",
    "text": "#182624",
    "muted": "#4a635f",
    "guide": "#d5ddd4",
    "wall": "#b8d7d1",
    "cpu": "#105a53",
    "tag": "#e7ece3",
}
LABELS = {
    "producer": "Producer slot",
    "render-frame": "Render frame",
    "spatial": "Spatial advance",
    "engine": "Engine advance",
    "resolve-frame": "Frame resolve",
    "complete": "Scheduler complete",
}
FONTS = Path("/usr/share/fonts/truetype/dejavu")


def font(size, weight="regular"):
    face = {"regular": "DejaVuSans.ttf", "bold": "DejaVuSans-Bold.ttf", "mono": "DejaVuSansMono.ttf"}
    return ImageFont.truetype(str(FONTS / face[weight]), size)


def view(rows, max_ms):
    img = Image.new("RGB", (1260, 790), C["paper"])
    draw = ImageDraw.Draw(img)

    def text(x, y, label, size, *, color="text", weight="regular", anchor=None):
        draw.text((x, y), label, font=font(size, weight), fill=C[color], anchor=anchor)

    def label_box(x, y, width, label):
        draw.rounded_rectangle((x, y, x + width, y + 34), radius=6, fill=C["tag"])
        text(x + 12, y + 7, label, 16, color="cpu", weight="bold")

    row = rows[0]
    text(49, 41, "WEIGHTED LIVE  /  SOFTWARE CAPTURE", 19, color="cpu", weight="bold")
    text(49, 75, "Where a producer slot spent time", 41, weight="bold")
    text(49, 137, "2,048 RGBW pixels  ·  64 movers  ·  40 Hz  ·  in-memory ArtDMX", 21, color="muted")
    draw.line((49, 184, 1210, 184), fill=C["guide"], width=2)
    label_box(49, 208, 274, f"SLOT {row['slot']}  /  SLOWEST #{row['rank']}")
    text(49, 260, f"{float(row['start_to_ready_ms']):.2f} ms", 32, weight="bold")
    text(49, 302, "start to ready", 18, color="muted")
    text(365, 260, f"{float(row['wake_ms']):.2f} ms", 32, weight="bold")
    text(365, 302, "wake lag", 18, color="muted")
    text(682, 260, row["target_source"].replace("-", " ").capitalize(), 32, weight="bold")
    text(682, 302, "delivery at target slot", 18, color="muted")
    draw.line((49, 344, 1210, 344), fill=C["guide"], width=2)

    x0, x1 = 315, 860
    scale = (x1 - x0) / max_ms
    for index in range(6):
        tick = max_ms * index / 5
        x = round(x0 + tick * scale)
        draw.line((x, 395, x, 683), fill=C["guide"], width=2)
        text(x, 704, f"{tick:g}", 15, color="muted", anchor="mm", weight="mono")
    text(x1 + 30, 704, "ms", 15, color="muted", anchor="mm", weight="mono")
    draw.rounded_rectangle((902, 365, 921, 381), radius=4, fill=C["wall"])
    text(927, 362, "Elapsed wall", 16, weight="bold")
    draw.rounded_rectangle((1057, 365, 1076, 381), radius=4, fill=C["cpu"])
    text(1083, 362, "Calling CPU", 16, weight="bold")

    for index, stage in enumerate(rows):
        y = 410 + index * 44
        wall, cpu = float(stage["wall_ms"]), float(stage["cpu_ms"])
        text(49 + (17 if index in (2, 3, 4) else 0), y + 4, LABELS[stage["stage"]], 20)
        draw.rounded_rectangle((x0, y, x0 + max(2, round(wall * scale)), y + 25), radius=5, fill=C["wall"])
        draw.rounded_rectangle((x0, y + 7, x0 + max(2, round(cpu * scale)), y + 18), radius=4, fill=C["cpu"])
        text(1002, y + 2, f"{wall:7.2f}", 18, anchor="ra", weight="mono")
        text(1159, y + 2, f"{cpu:7.2f}", 18, anchor="ra", weight="mono")
    draw.line((49, 730, 1210, 730), fill=C["guide"], width=2)
    text(49, 749, "Stage intervals are nested. Calling CPU excludes worker-thread CPU.", 19, color="muted")
    return img


def main(table, output_dir):
    ranks = defaultdict(list)
    with open(table, newline="") as source:
        for row in csv.DictReader(source, delimiter="\t"):
            ranks[int(row["rank"])].append(row)
    largest = max(float(row["wall_ms"]) for rows in ranks.values() for row in rows)
    step = max(1, math.ceil(largest / 25)) * 5
    frames = [view(rows, step * 5) for _, rows in sorted(ranks.items())]
    output_dir = Path(output_dir)
    frames[0].save(output_dir / "producer-stages.png")
    frames[0].save(output_dir / "producer-stages.gif", append_images=frames[1:], save_all=True,
                   duration=[2700] * len(frames), loop=0, optimize=False)


if __name__ == "__main__":
    main(*sys.argv[1:])
