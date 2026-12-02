from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

directory = Path(__file__).parent
width = 64
height = 32
frame_count = 24
tick_stride_ms = 100
scale = 5
rgb_count = width * height * 3

raw = (directory / "packet-rgb.bin").read_bytes()
assert len(raw) == frame_count * rgb_count * 2
assert len({raw[i:i + rgb_count * 2] for i in range(0, len(raw), rgb_count * 2)}) == frame_count

font_directory = Path("/usr/share/fonts/truetype/dejavu")
heading = ImageFont.truetype(font_directory / "DejaVuSans-Bold.ttf", 23)
label = ImageFont.truetype(font_directory / "DejaVuSans-Bold.ttf", 14)
small = ImageFont.truetype(font_directory / "DejaVuSans.ttf", 12)
clock_face = ImageFont.truetype(font_directory / "DejaVuSansMono.ttf", 12)

left = 24
right = 376
top = 91
size = (width * scale, height * scale)
frames = []
for number in range(frame_count):
    offset = number * rgb_count * 2
    wash = raw[offset:offset + rgb_count]
    keyhole = raw[offset + rgb_count:offset + rgb_count * 2]
    assert wash != keyhole
    frame = Image.new("RGB", (720, 293), "#101a2b")
    draw = ImageDraw.Draw(frame)
    draw.text((left, 15), "Keyhole bloom on 2,048 RGB pixels", font=heading, fill="#f3f7ff")
    draw.text((left, 45), "Two synchronised outputs from the benchmark’s in-memory ArtDMX sink",
              font=small, fill="#b9c9de")
    draw.text((left, 70), "Wash only", font=label, fill="#f3f7ff")
    draw.text((right, 70), "Wash + keyhole multiply", font=label, fill="#f3f7ff")
    for x, payload in [(left, wash), (right, keyhole)]:
        draw.rectangle((x - 1, top - 1, x + size[0], top + size[1]), outline="#59687c", width=1)
        pixels = Image.frombytes("RGB", (width, height), payload)
        # Fixture row 0 is the bottom of the physical grid.
        pixels = pixels.transpose(Image.Transpose.FLIP_TOP_BOTTOM)
        frame.paste(pixels.resize(size, resample=Image.Resampling.NEAREST), (x, top))

    draw.text((left, 265), "Tolglow fc31d280 · Afterglow b80b3452 · 24 captured frames",
              font=small, fill="#b9c9de")
    seconds = (25 + number * tick_stride_ms) / 1000
    draw.text((696, 265), f"{seconds:5.3f} s show time", anchor="ra",
              font=clock_face, fill="#b9c9de")
    frames.append(frame)

# APNG preserves every colour byte. GIF reproduces the same frame sequence
# with the format's per-frame palette and no dithering.
lossless_path = directory / "pixel-keyhole-artdmx.png"
gif_path = directory / "pixel-keyhole-artdmx.gif"
frames[0].save(lossless_path, save_all=True, append_images=frames[1:],
               duration=tick_stride_ms, loop=0, optimize=True)
paletted = [frame.quantize(colors=256, method=Image.Quantize.MEDIANCUT,
                          dither=Image.Dither.NONE) for frame in frames]
paletted[0].save(gif_path, save_all=True, append_images=paletted[1:],
                 duration=tick_stride_ms, loop=0, disposal=2, optimize=False)

with Image.open(lossless_path) as animation:
    assert animation.n_frames == len(frames)
    for index, frame in enumerate(frames):
        animation.seek(index)
        assert animation.info["duration"] == tick_stride_ms
        assert animation.convert("RGB").tobytes() == frame.tobytes()

with Image.open(gif_path) as animation:
    assert animation.n_frames == len(frames)
    for index in range(animation.n_frames):
        animation.seek(index)
        assert animation.info["duration"] == tick_stride_ms
