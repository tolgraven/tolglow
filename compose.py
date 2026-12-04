"""Arrange the actual Wayang and tethered Push display captures."""
from pathlib import Path
import sys

from PIL import Image, ImageDraw, ImageFont

captures, out = (Path(arg) for arg in sys.argv[1:])
out.mkdir(parents=True, exist_ok=True)
fonts = Path('/usr/share/fonts/truetype/dejavu')


def font(size, bold=False):
    return ImageFont.truetype(str(fonts / ('DejaVuSans-Bold.ttf' if bold else 'DejaVuSans.ttf')), size)


def page(step, title, caption):
    canvas = Image.new('RGB', (1008, 500), '#111823')
    draw = ImageDraw.Draw(canvas)
    draw.text((24, 18), title, font=font(31), fill='#f1f5f8')
    draw.text((25, 61), caption, font=font(16), fill='#a4b3c2')
    for y, device, label in [(104, 'push-2', 'PUSH 2 · WAYANG RENDERER'),
                             (302, 'push-3', 'PUSH 3 · TETHERED DISPLAY')]:
        draw.text((24, y), label, font=font(16, bold=True), fill='#90dcc1')
        with Image.open(captures / f'{device}-{step}.png') as display:
            assert display.size == (960, 160)
            canvas.paste(display.convert('RGB'), (24, y + 25))
    return canvas


opened = page('open', 'Choose an LFO period', 'Beats are columns. Cycles are rows. The current period comes from the show.')
staged = page('staged', 'Stage 1/3 beat per cycle', 'The pad at one beat and three cycles stages an exact fraction.')
reopened = page('reopened', 'Apply and reopen', 'The show now supplies the exact 1/3 beat period to both displays.')
staged.save(out / 'push-period-picker.png', optimize=True)
opened.save(out / 'push-period-picker.gif', save_all=True, append_images=[staged, reopened],
            duration=[1250, 2200, 1850], loop=0)
