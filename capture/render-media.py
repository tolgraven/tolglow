from pathlib import Path
import sys

from PIL import Image

root = Path(sys.argv[1]) if len(sys.argv) > 1 else Path(__file__).parent


def load(name):
    with Image.open(root / name) as screenshot:
        return screenshot.convert('RGB')


for source, output in [
    ('baseline-moving-before.png', 'envelope-before.png'),
    ('final-moving-saved.png', 'envelope-after.png'),
    ('final-repl-updated.png', 'envelope-repl-update.png'),
    ('final-stepped-instant.png', 'envelope-stepped.png'),
    ('final-narrow.png', 'envelope-narrow.png'),
    ('final-narrow-reduced.png', 'envelope-narrow-reduced.png'),
]:
    load(source).save(root / output, optimize=True)

screenshots = [load(name) for name in (
    'final-moving-before.png', 'final-moving-draft.png', 'final-moving-saved.png',
    'final-motion-1.png', 'final-motion-2.png', 'final-motion-3.png',
)]
width = max(frame.width for frame in screenshots)
height = max(frame.height for frame in screenshots)
montage = Image.new('RGB', (width, height * len(screenshots)))
frames = []
for index, screenshot in enumerate(screenshots):
    frame = Image.new('RGB', (width, height), screenshot.getpixel((0, 0)))
    frame.paste(screenshot)
    montage.paste(frame, (0, index * height))
    frames.append(frame)

palette = montage.quantize(colors=192)
frames = [frame.quantize(palette=palette, dither=Image.Dither.NONE) for frame in frames]
output = root / 'envelope-mid-move.gif'
frames[0].save(output, save_all=True, append_images=frames[1:], duration=[1850, 2200, 1950, 700, 700, 2000],
               loop=0, optimize=True, disposal=2)
assert output.stat().st_size < 1_000_000
