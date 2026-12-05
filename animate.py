"""Crop and animate the Snapshot pane from the actual Studio screenshots."""
from pathlib import Path
import sys
from PIL import Image, ImageOps


def snapshot_pane(path):
    image = Image.open(path).convert('RGB')
    # The desktop layout has two equal-width panes with a 12 px gutter.
    pane_width = (image.width - 12) // 2
    # Leave the controls above Snapshot and the Candidate look form below it out.
    pane = image.crop((0, 106, pane_width, image.height - 138))
    return ImageOps.expand(pane, border=8, fill=image.getpixel((image.width - 1, 0)))


folder = Path(sys.argv[1])
frames = [snapshot_pane(folder / f'{name}.png') for name in ('active', 'released', 'expired')]
frames[0].save(folder / 'performer-holds-observation.png')
size = (max(frame.width for frame in frames), max(frame.height for frame in frames))
canvases = []
for frame in frames:
    canvas = Image.new('RGB', size, frame.getpixel((0, 0)))
    canvas.paste(frame, (0, 0))
    canvases.append(canvas)
canvases[0].save(folder / 'performer-holds-observation.gif', save_all=True,
                 append_images=canvases[1:], duration=[3000, 3000, 3000], loop=0)
