import csv
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

root = Path(__file__).parent
capture = list(csv.DictReader((root / 'raw-final.csv').open()))
canvas = Image.new('RGB', (1250, 665), '#141918')
draw = ImageDraw.Draw(canvas)
fonts = Path('/usr/share/fonts/truetype/dejavu')
large = ImageFont.truetype(str(fonts / 'DejaVuSans-Bold.ttf'), 32)
section = ImageFont.truetype(str(fonts / 'DejaVuSans-Bold.ttf'), 23)
body = ImageFont.truetype(str(fonts / 'DejaVuSans.ttf'), 16)
small = ImageFont.truetype(str(fonts / 'DejaVuSansMono.ttf'), 16)
ink, muted, line = '#e6ebe7', '#a8b7ae', '#414d46'


def text(x, y, value, font=body, color=ink):
    draw.text((x, y), value, font=font, fill=color)


def pixels(x, y, cells):
    for i, cell in enumerate(cells.split('|')):
        start = x + 36 * i
        rgb = tuple(map(int, cell.split('/')))
        draw.rounded_rectangle((start, y, start + 30, y + 31), radius=4, fill=rgb, outline=line, width=1)


text(48, 36, 'Matrix chases projected onto strips', large)
text(50, 82, 'Captured RGB values from the source matrix and translated strip at 120 BPM.', body, muted)

for axis, count, top in [('column', 4, 140), ('row', 3, 384)]:
    taken = [f'{beat + .02:.2f}' for beat in range(5)]
    frames = {row['elapsed_beat']: row for row in capture
              if row['axis'] == axis and row['serpentine_wiring'] == 'true' and row['bpm'] == '120'}
    draw.rounded_rectangle((48, top, 1200, top + 214), radius=12, fill='#1d2622', outline=line)
    text(70, top + 17, f'{count} matrix {axis}s → {count} strip pixels', section)
    text(70, top + 91, 'Source samples', body, muted)
    text(70, top + 143, 'Translated strip', body, muted)
    for index, beat in enumerate(taken):
        x = 225 + 185 * index
        frame = frames[beat]
        text(x, top + 63, f'Beat {beat}', small, muted)
        pixels(x, top + 84, frame['source_rgb'])
        pixels(x, top + 136, frame['translated_rgb'])

text(49, 622, 'Serpentine wiring · Final Tolglow e066d65 / Afterglow b191f62 · Capture sink only', body, muted)
canvas.save(root / 'dominant-axis-capture.png', optimize=True)
