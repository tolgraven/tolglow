"""Compose captions around original Chromium captures, leaving canvas pixels intact."""

import argparse
import hashlib
import json
from pathlib import Path

from PIL import Image, ImageChops, ImageDraw, ImageFont, ImageStat

ROOT = Path(__file__).resolve().parent
FONT_DIR = Path("/usr/share/fonts/truetype/dejavu")
BG = "#10141d"
CARD = "#171e2b"
BORDER = "#323e52"
TEXT = "#eef3fc"
LIGHT = "#c8d3e2"
MUTED = "#a7b6ca"
GREEN = "#9ce5c7"
RED = "#ffb4ad"


def font(size, name="DejaVuSans"):
    return ImageFont.truetype(str(FONT_DIR / (name + ".ttf")), size)


def draw_text(draw, point, text, size, color=TEXT, name="DejaVuSans"):
    draw.text(point, text, font=font(size, name), fill=color)


def read_capture(build, stage):
    folder = ROOT / build
    row = json.loads((folder / (stage + ".json")).read_text())
    image = Image.open(folder / (stage + ".png")).convert("RGB")
    # Failure captures include the renderer's real status under the canvas.
    # This composition annotates the canvas. The full source captures stay in the archive.
    return row, image.crop((0, 0, *row["canvas"]))


def add_card(sheet, point, build, stage, context, heading, detail):
    x, y = point
    row, room = read_capture(build, stage)
    draw = ImageDraw.Draw(sheet)
    draw.rounded_rectangle((x, y, x + 460, y + 330), 12, fill=CARD, outline=BORDER)
    draw_text(draw, (x + 14, y + 10), context, 12, RED if row["failure"] else GREEN, "DejaVuSans-Bold")
    draw_text(draw, (x + 14, y + 30), heading, 17, TEXT, "DejaVuSans-Bold")
    sheet.paste(room, (x + 14, y + 62))
    draw_text(draw, (x + 14, y + 310), detail, 12, LIGHT)


def make_images():
    cover = Image.new("RGB", (964, 1176), BG)
    draw = ImageDraw.Draw(cover)
    draw_text(draw, (16, 16), "Studio Room resumes with an unplaced dimmer", 31, TEXT, "DejaVuSans-Bold")
    draw_text(draw, (18, 60), "Issue #962   /   Shipped preview bundles in Chromium with SwiftShader", 15, MUTED)
    for point, build, stage, context, heading, detail in [
        ((16, 98), "baseline", "desktop-unplaced", "BASELINE   /   DESKTOP WORKER", "Reveal stopped at show frame 1", "Preview unavailable: n is not iterable"),
        ((488, 98), "fixed", "desktop-unplaced", "FIXED   /   DESKTOP WORKER", "Reveal presented show frame 2", "1 lit fixture at the origin with position omitted"),
        ((16, 444), "fixed", "low-meshless", "FIXED   /   LOW QUALITY", "33 lit fixtures, 32 meshes", "The unplaced dimmer rendered as a beam only."),
        ((488, 444), "fixed", "low-meshed", "FIXED   /   LOW QUALITY", "32 lit fixtures, 32 meshes", "The dimmer mesh and optical origin were both [0, 0, 0]."),
        ((16, 790), "fixed", "desktop-placed", "FIXED   /   DESKTOP WORKER", "The same dimmer at [1, 3, -2]", "Frame 3 presented with the fixture and lit floor."),
        ((488, 790), "fixed", "desktop-null", "FIXED   /   DESKTOP WORKER", "Reveal after removing placement", "Frame 4 presented with an explicit null position."),
    ]:
        add_card(cover, point, build, stage, context, heading, detail)
    draw_text(draw, (18, 1136), "Browser screenshots at 1×. The baseline retained its last dark frame after the worker failed.", 13, MUTED)
    cover.save(ROOT / "room-regression.png", optimize=True)

    sequence = [
        ("baseline", "desktop-dark", "BASELINE   /   DESKTOP WORKER", "Room opens while the dimmer is dark", "Show frame 1 presented", 1450),
        ("baseline", "desktop-unplaced", "BASELINE   /   DESKTOP WORKER", "Hide, light the dimmer, reveal Room", "Stopped at frame 1. Preview unavailable.", 2200),
        ("fixed", "desktop-unplaced", "FIXED   /   DESKTOP WORKER", "Hide, light the dimmer, reveal Room", "Frame 2 presented with the dimmer at the origin.", 2200),
        ("fixed", "desktop-placed", "FIXED   /   DESKTOP WORKER", "Place the same dimmer at [1, 3, -2]", "Frame 3 presented with the fixture and lit floor.", 2000),
        ("fixed", "desktop-null", "FIXED   /   DESKTOP WORKER", "Remove placement and reveal again", "Frame 4 presented with an explicit null position.", 1700),
        ("fixed", "desktop-blackout", "FIXED   /   DESKTOP WORKER", "Turn the dimmer off", "Frame 5 presented with zero active fixture lights.", 1400),
        ("fixed", "low-meshless", "FIXED   /   LOW QUALITY", "33 lit fixtures, 32 meshes", "The unplaced dimmer used the beam-only path.", 1850),
        ("fixed", "low-meshed", "FIXED   /   LOW QUALITY", "32 lit fixtures, 32 meshes", "The unplaced mesh and optics both used the origin.", 1850),
    ]
    frames, durations = [], []
    for build, stage, context, heading, detail, milliseconds in sequence:
        frame = Image.new("RGB", (480, 350), BG)
        add_card(frame, (10, 10), build, stage, context, heading, detail)
        frames.append(frame.quantize(colors=128, dither=Image.Dither.NONE))
        durations.append(milliseconds)
    frames[0].save(ROOT / "room-regression.gif", save_all=True, append_images=frames[1:],
                   duration=durations, loop=0, optimize=True, disposal=2)


def sha256(file):
    return hashlib.sha256(file.read_bytes()).hexdigest()


def make_report(baseline, fixed, baseline_assets, fixed_assets, browser):
    variants = [("baseline", baseline, baseline_assets), ("fixed", fixed, fixed_assets)]
    runs = {}
    for build, revision, assets in variants:
        captures = {}
        for file in sorted((ROOT / build).glob("*.json")):
            stage = file.stem
            observation, _ = read_capture(build, stage)
            captures[stage] = observation
        runs[build] = {
            "revision": revision,
            "asset_sha256": {name: sha256(assets / name) for name in ("preview.js", "preview-worker.js")},
            "observations": captures,
        }
    _, dark = read_capture("fixed", "desktop-dark")
    comparisons = {}
    for name in ("desktop-unplaced", "desktop-placed", "desktop-null", "desktop-blackout"):
        _, actual = read_capture("fixed", name)
        diff = ImageChops.difference(dark, actual)
        comparisons[name] = {
            "identical_to_dark": diff.getbbox() is None,
            "pixels_with_any_RGB_delta_over_10": sum(max(pixel) > 10 for pixel in diff.get_flattened_data()),
            "mean_absolute_RGB_delta": [round(value, 3) for value in ImageStat.Stat(diff).mean],
        }
    report = {
        "issue": 962, "browser": browser, "pipeline": "Headless Linux Chromium; ANGLE with SwiftShader",
        "boundary": "Projected rig and output rows at the browser API, loopback HTTP, no live fixtures",
        "fixed_desktop_canvas_comparisons_against_initial_dark": comparisons,
        **runs,
    }
    (ROOT / "report.json").write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--baseline", required=True)
    parser.add_argument("--fixed", required=True)
    parser.add_argument("--baseline-assets", type=Path, required=True)
    parser.add_argument("--fixed-assets", type=Path, required=True)
    parser.add_argument("--browser", required=True)
    args = parser.parse_args()
    make_report(**vars(args))
    make_images()
