"""Build the inline animation from the three screenshots produced by replay.cjs."""

import json
from pathlib import Path

from PIL import Image, ImageChops

directory = Path(__file__).parent
files = ["after.png", "tilt-updated.png", "tilt-returned.png"]
images = [Image.open(directory / name).convert("RGB") for name in files]
assert all(image.size == (960, 160) for image in images)
assert ImageChops.difference(images[0], images[2]).getbbox() is None

change = ImageChops.difference(images[0], images[1]).getbbox()
assert change is not None
left, top, right, bottom = change
assert 360 <= left < right <= 480
assert 122 <= top < bottom <= 160

sample = Image.new("RGB", (960, 320))
sample.paste(images[0], (0, 0))
sample.paste(images[1], (0, 160))
palette = sample.quantize(colors=256)
frames = [image.quantize(palette=palette, dither=Image.Dither.NONE) for image in images]
durations = [1500, 2200, 1200]
motion = directory / "tilt-update.gif"
frames[0].save(motion, save_all=True, append_images=frames[1:], duration=durations, loop=0, disposal=2)

with Image.open(motion) as animation:
    assert animation.n_frames == 3
    for frame, duration in enumerate(durations):
        animation.seek(frame)
        assert animation.info["duration"] == duration

receipt = {"pixelChangeBounds": list(change), "tiltReadouts": [-0.5, -0.25, -0.5],
           "holdMilliseconds": durations, "returnedToInitialPixels": True}
(directory / "motion-receipt.json").write_text(json.dumps(receipt, indent=2) + "\n")
