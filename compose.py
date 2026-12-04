from pathlib import Path
import sys

from PIL import Image, ImageDraw, ImageFont

frames, out = (Path(arg) for arg in sys.argv[1:])
fonts = Path('/usr/share/fonts/truetype/dejavu')


def font(size, bold=False):
    face = 'DejaVuSans-Bold.ttf' if bold else 'DejaVuSans.ttf'
    return ImageFont.truetype(str(fonts / face), size)


panels = [
    ('width-open', 'Open the Pulse width picker', 'The running LFO starts at four beats with a half-cycle pulse width.'),
    ('width-staged', 'Stage a two-beat pulse', 'One third of the cycle is high. The show keeps the old binding until Apply.'),
    ('slope-staged', 'Soften the pulse edges', 'A two-thirds slope setting changes the draft preview. The width stays at one third.'),
]


def page(name, title, subtitle):
    canvas = Image.new('RGB', (812, 712), '#111823')
    draw = ImageDraw.Draw(canvas)
    draw.text((24, 17), title, font=font(30, bold=True), fill='#f1f5f8')
    draw.text((25, 59), subtitle, font=font(14), fill='#a4b3c2')
    with Image.open(frames / f'{name}.png') as capture:
        capture = capture.convert('RGB')
        capture.thumbnail((764, 608), Image.Resampling.LANCZOS)
        x = (canvas.width - capture.width) // 2
        canvas.paste(capture, (x, 90))
    return canvas


captures = [page(*panel) for panel in panels]
captures[1].save(out / 'studio-waveform-shape.png', optimize=True)
captures[0].save(out / 'studio-waveform-shape.gif', save_all=True, append_images=captures[1:],
                 duration=[1400, 2400, 2400], loop=0)
