"""Stack the released and candidate Chromium screenshots for each replay phase."""

from pathlib import Path

from PIL import Image

directory = Path(__file__).parent
phases = ["touch", "linger", "retouch", "expired"]
durations = [1500, 1700, 1700, 1300]
frames = []
for phase in phases:
    frame = Image.new("RGB", (960, 320))
    for mode, y in [("before", 0), ("after", 160)]:
        image = Image.open(directory / f"{mode}-{phase}.png").convert("RGB")
        assert image.size == (960, 160)
        frame.paste(image, (0, y))
    frames.append(frame)

sample = Image.new("RGB", (960, 320 * len(frames)))
for i, frame in enumerate(frames):
    sample.paste(frame, (0, i * 320))
palette = sample.quantize(colors=256)
frames = [frame.quantize(palette=palette, dither=Image.Dither.NONE) for frame in frames]
animation_path = directory / "vector-panel-comparison.gif"
frames[0].save(animation_path, save_all=True, append_images=frames[1:],
               duration=durations, loop=0, disposal=2)

with Image.open(animation_path) as animation:
    assert animation.n_frames == len(phases)
    for i, duration in enumerate(durations):
        animation.seek(i)
        assert animation.info["duration"] == duration
