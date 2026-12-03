#!/usr/bin/env python3
"""Draw a still and a four-step GIF from the published Tolglow #1050 digests."""

import argparse
import re
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

HERE = Path(__file__).resolve().parent
SIZE = (1120, 575)
SCALE = 2
FOCUS = 370
FRAMES = range(368, 372)
FRAME_INTERVAL_MS = 125
ANCHOR_MS = 46375
BPM = 120
COLUMN_X = (277, 483, 689, 895)
CELL_WIDTH = 180

BACKGROUND = "#f5f7fb"
WHITE = "#ffffff"
INK = "#142239"
MUTED = "#43556a"
BORDER = "#d8e1eb"
ACCENT = "#075985"
BLUE_FILL = "#e0f2fe"
HOLD_INK = "#803a00"
HOLD_FILL = "#fff0d6"


def load_digests(path):
    vectors = re.fullmatch(r"\s*\[\s*\[([^\[\]]+)\]\s*\[([^\[\]]+)\]\s*\]\s*", path.read_text())
    if vectors is None:
        raise ValueError("Expected the two published EDN integer vectors")
    timed, replay = (tuple(map(int, vector.split())) for vector in vectors.groups())
    if len(timed) != 512 or len(replay) != 512:
        raise ValueError("Expected 512 hashes in each published vector")
    changed = [index for index, pair in enumerate(zip(timed, replay)) if pair[0] != pair[1]]
    if changed != [FOCUS] or timed[FOCUS] != timed[FOCUS - 1]:
        raise ValueError("Expected one timed hash to repeat its predecessor at frame 370")
    return timed, replay


def render(timed, replay, active, font_dir):
    image = Image.new("RGB", tuple(value * SCALE for value in SIZE), BACKGROUND)
    draw = ImageDraw.Draw(image)

    def label(x, y, value, size, color=INK, face="DejaVuSans", anchor="la"):
        font = ImageFont.truetype(str(font_dir / f"{face}.ttf"), size * SCALE)
        draw.text((x * SCALE, y * SCALE), value, font=font, fill=color, anchor=anchor)

    def box(x, y, width, height, fill, outline=None, radius=12, stroke=1):
        coords = tuple(point * SCALE for point in (x, y, x + width, y + height))
        draw.rounded_rectangle(coords, radius=radius * SCALE, fill=fill, outline=outline,
                               width=stroke * SCALE)

    label(45, 28, "The timed run held one frame", 45, face="DejaVuSans-Bold")
    label(46, 88, "Offline rehearsal  /  Captured DMX packet hashes", 25, MUTED)

    box(261, 140, 830, 287, WHITE, BORDER, radius=16)
    offset = active - FRAMES.start
    box(COLUMN_X[offset] - 6, 148, CELL_WIDTH + 12, 271, BLUE_FILL, ACCENT,
        stroke=2)

    label(45, 224, "Timed run", 27, face="DejaVuSans-Bold")
    label(46, 260, "500 ms deadline", 22, MUTED)
    label(45, 329, "Default run", 27, face="DejaVuSans-Bold")
    label(46, 365, "Logical time", 22, MUTED)

    for index, x in zip(FRAMES, COLUMN_X):
        center = x + CELL_WIDTH // 2
        time_ms = ANCHOR_MS + (index - FOCUS) * FRAME_INTERVAL_MS
        beat = time_ms * BPM / 60_000
        label(center, 158, f"Beat {beat:.2f}", 23, face="DejaVuSans-Bold", anchor="ma")
        label(center, 187, f"{time_ms:,} ms  ·  #{index}", 17, MUTED, anchor="ma")

        focus = index == FOCUS
        box(x, 218, CELL_WIDTH, 86, HOLD_FILL if focus else WHITE, BORDER)
        box(x, 322, CELL_WIDTH, 86, BLUE_FILL if focus else WHITE, BORDER)
        label(center, 232, str(timed[index]), 23, HOLD_INK if focus else INK,
              "DejaVuSansMono", "ma")
        label(center, 336, str(replay[index]), 23, ACCENT if focus else INK,
              "DejaVuSansMono", "ma")
        if focus:
            label(center, 268, "Previous packet", 17, HOLD_INK, "DejaVuSans-Bold", "ma")
            label(center, 372, "Expected packet", 17, ACCENT, "DejaVuSans-Bold", "ma")
        else:
            for y in (268, 372):
                label(center, y, "Matching hash", 17, MUTED, anchor="ma")

    note = {
        368: "Both paths start this window with the same packet hash.",
        369: "Both paths match at the frame just before the deadline.",
        370: "Timed keeps frame #369’s packet. Default renders frame #370.",
        371: "At frame #371, the two packet hashes match again.",
    }
    box(45, 448, 1046, 64, INK, radius=12)
    label(68, 465, note[active], 24, WHITE, "DejaVuSans-Bold")
    label(46, 532, "Hashes mark packet equality only. No physical output. Step pacing is illustrative.",
          19, MUTED)
    return image.resize(SIZE, Image.Resampling.LANCZOS)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", type=Path, default=HERE / "published-failure-digests.edn")
    parser.add_argument("--output", type=Path, default=HERE)
    parser.add_argument("--font-dir", type=Path, default=Path("/usr/share/fonts/truetype/dejavu"))
    options = parser.parse_args()

    timed, replay = load_digests(options.input)
    frames = [render(timed, replay, index, options.font_dir) for index in FRAMES]
    options.output.mkdir(parents=True, exist_ok=True)
    frames[FOCUS - FRAMES.start].save(options.output / "held-frame.png", optimize=True)
    palette = frames[FOCUS - FRAMES.start].quantize(colors=256, method=Image.Quantize.MEDIANCUT)
    gif = [frame.quantize(palette=palette, dither=Image.Dither.NONE) for frame in frames]
    gif[0].save(options.output / "held-frame.gif", save_all=True, append_images=gif[1:],
                duration=[1250, 1450, 2750, 1600], loop=0, disposal=1, optimize=True)


if __name__ == "__main__":
    main()
