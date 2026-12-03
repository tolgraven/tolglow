from argparse import ArgumentParser
import json
from pathlib import Path

from PIL import Image, ImageChops, ImageDraw, ImageFont

parser = ArgumentParser()
parser.add_argument("--font-dir", type=Path, default=Path("/usr/share/fonts/truetype/dejavu"))
font_dir = parser.parse_args().font_dir

root = Path(__file__).parent
before = json.loads((root / "before.json").read_text())
after = json.loads((root / "after.json").read_text())
arms = (before, after)


def rgb24(value):
    return ((value >> 16) & 255, (value >> 8) & 255, value & 255)


def rgbhex(value):
    return "#" + "".join(f"{channel:02X}" for channel in value)


def palette(arm, phase):
    return arm["paletteBytes"][phase]


notes = list(range(36, 100))
assert [arm["revision"][:8] for arm in arms] == ["1e37b88e", "5e4982c2"]
assert palette(before, "initial") == palette(after, "initial")
assert palette(before, "edited") == palette(before, "initial")
assert palette(after, "edited")[1:] == palette(after, "initial")[1:]
for arm in arms:
    assert arm["request"]["note"] == 36
    for phase in ("initial", "edited", "repeated"):
        assert [pad["note"] for pad in palette(arm, phase)] == notes
    assert palette(arm, "edited") == palette(arm, "repeated")
assert before["colorWrites"] == []
assert after["colorWrites"] == [{"kind": "chain", "key": "color", "input": after["request"]["color"]}]

background = (13, 20, 33)
surface = (23, 34, 52)
panel_border = (46, 61, 81)
ink = (244, 249, 253)
muted = (172, 190, 208)
pad_ink = (22, 29, 42)
accent = (140, 212, 240)

WIDTH, HEIGHT = (1120, 710)
PANEL_X = (42, 574)
PAD_WIDTH, PAD_HEIGHT = (48, 37)
DX, DY = (55, 45)
GRID_Y = 218

font_paths = {
    "regular": font_dir / "DejaVuSans.ttf",
    "bold": font_dir / "DejaVuSans-Bold.ttf",
    "mono": font_dir / "DejaVuSansMono.ttf",
}
fonts = {}


def font(face, size):
    key = (face, size)
    if key not in fonts:
        fonts[key] = ImageFont.truetype(str(font_paths[face]), size)
    return fonts[key]


def text(draw, at, value, size, face="regular", color=ink, anchor=None):
    draw.text(at, value, font=font(face, size), fill=color, anchor=anchor)


def tile_position(column, index):
    y, x = divmod(index, 8)
    return (PANEL_X[column] + 37 + x * DX, GRID_Y + y * DY)


def grid(draw, column, phase, after_edit, repeated):
    start = PANEL_X[column]
    arm = arms[column]
    draw.rounded_rectangle((start, 140, start + 504, 590), radius=17,
                           fill=surface, outline=panel_border, width=1)
    title = ("Master · before fix", "Candidate · after fix")[column]
    text(draw, (start + 28, 158), title, 23, "bold")
    text(draw, (start + 28, 192), arm["revision"][:8], 14, "mono", muted)
    if repeated:
        summary = "Repeat · 0 writes"
    elif after_edit:
        count = len(arm["colorWrites"])
        summary = f"{count} chain color write" + ("s" if count != 1 else "")
    else:
        summary = "64 captured chains"
    text(draw, (start + 477, 196), summary, 14, color=muted, anchor="rm")
    for index, pad in enumerate(palette(arm, phase)):
        x, y = tile_position(column, index)
        fill = tuple(pad["rgb"])
        box = (x, y, x + PAD_WIDTH, y + PAD_HEIGHT)
        if pad["note"] == 36:
            draw.rounded_rectangle((x - 3, y - 3, x + PAD_WIDTH + 3, y + PAD_HEIGHT + 3),
                                   radius=8, outline=ink, width=2)
        draw.rounded_rectangle(box, radius=5, fill=fill)
        text(draw, (x + PAD_WIDTH / 2, y + PAD_HEIGHT / 2), str(pad["note"]),
             15, "mono", pad_ink, "mm")


def footer(draw, phase, include_request):
    text(draw, (42, 607), "Ember · Note 36", 19, "bold")
    text(draw, (42, 640), "Pad values shown in note order 36–99", 13, color=muted)
    colors = [
        rgb24(after["request"]["color"]),
        tuple(palette(before, phase)[0]["rgb"]),
        tuple(palette(after, phase)[0]["rgb"]),
    ]
    for index, (caption, color) in enumerate(zip(("Edit requested", "Master readback", "Candidate readback"), colors)):
        if index == 0 and not include_request:
            continue
        x = 349 + index * 243
        draw.rounded_rectangle((x, 611, x + 45, 654), radius=6, fill=color)
        text(draw, (x + 56, 609), caption, 14, color=muted)
        text(draw, (x + 56, 634), rgbhex(color), 18, "mono")


def frame(phase, title, *, include_request, after_edit=False, repeated=False):
    image = Image.new("RGB", (WIDTH, HEIGHT), background)
    draw = ImageDraw.Draw(image)
    text(draw, (42, 26), "Drum Rack color reconciliation", 38, "bold")
    text(draw, (42, 80), "Synthetic LiveAPI capture · No physical Push", 17, color=muted)
    text(draw, (1079, 113), title, 16, "bold", accent, "rm")
    for column in range(2):
        grid(draw, column, phase, after_edit, repeated)
    footer(draw, phase, include_request)
    return image


def verify_pad_pixels(image, phase):
    for column, arm in enumerate(arms):
        for index, pad in enumerate(palette(arm, phase)):
            x, y = tile_position(column, index)
            assert image.getpixel((x + 7, y + 6)) == tuple(pad["rgb"])


stages = [
    ("initial", frame("initial", "Initial rack readback", include_request=False), 1050),
    ("initial", frame("initial", "Same edit sent to both", include_request=True), 1150),
    ("edited", frame("edited", "Readback after the color edit", include_request=True, after_edit=True), 2350),
    ("repeated", frame("repeated", "Readback after repeating the request",
                       include_request=True, repeated=True), 1450),
]
stages[2][1].save(root / "rack-palette.png")

# Reserve the captured colors explicitly so GIF quantization keeps their bytes.
reserved = {background, surface, panel_border, ink, muted, pad_ink, accent, rgb24(after["request"]["color"])}
for arm in arms:
    for pad in palette(arm, "edited"):
        reserved.add(tuple(pad["rgb"]))
colors = sorted(reserved)
base = stages[2][1].quantize(colors=239).getpalette()
for index in range(0, len(base), 3):
    color = tuple(base[index:index + 3])
    if len(color) == 3 and color not in colors:
        colors.append(color)
    if len(colors) == 256:
        break
colors.extend([(0, 0, 0)] * (256 - len(colors)))
indexed_palette = Image.new("P", (1, 1))
indexed_palette.putpalette([channel for color in colors for channel in color])
swatches = {rgb24(after["request"]["color"])}
for arm in arms:
    swatches.update(tuple(pad["rgb"]) for pad in palette(arm, "edited"))


def exact_indexed(image):
    indexed = image.quantize(palette=indexed_palette, dither=Image.Dither.NONE)
    for color in sorted(swatches):
        channels = ImageChops.difference(image, Image.new("RGB", image.size, color)).split()
        delta = ImageChops.lighter(ImageChops.lighter(channels[0], channels[1]), channels[2])
        exact = delta.point(lambda value: 255 if value == 0 else 0)
        indexed.paste(colors.index(color), (0, 0), exact)
    return indexed


images = [exact_indexed(image) for _, image, _ in stages]
gif = root / "rack-palette.gif"
images[0].save(gif, save_all=True, append_images=images[1:],
               duration=[length for _, _, length in stages], loop=0, optimize=False)

verify_pad_pixels(Image.open(root / "rack-palette.png").convert("RGB"), "edited")
with Image.open(gif) as animation:
    assert animation.n_frames == len(stages)
    for index, (phase, _, _) in enumerate(stages):
        animation.seek(index)
        verify_pad_pixels(animation.convert("RGB"), phase)
