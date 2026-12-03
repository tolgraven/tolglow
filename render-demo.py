import re
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

root = Path(__file__).parent
report = (root / 'outliers.txt').read_text()
producer = re.search(r'Producer slot (\d+) — (.+) on the capture clock, (.+) wall elapsed', report)
publisher = re.search(r'Publisher at target — (slot \d+) (.+)', report)
source = re.search(r'Deliveries of this producer source — (.+)', report)
assert producer and publisher and source

font_root = Path('/usr/share/fonts/truetype/dejavu')
font = lambda family, size: ImageFont.truetype(str(font_root / family), size)
title = font('DejaVuSans-Bold.ttf', 38)
intro = font('DejaVuSans.ttf', 21)
label = font('DejaVuSans-Bold.ttf', 20)
value = font('DejaVuSansMono.ttf', 21)
explanation = font('DejaVuSans.ttf', 21)

rows = [
    ('Producer interval', f'Slot {producer[1]}   {producer[2]}   ·   {producer[3]} elapsed'),
    ('Publisher at target', f'{publisher[1].capitalize()}   {publisher[2]}'),
    ('Deliveries from this producer', source[1].capitalize()),
]
notes = [
    'Start to ready measures elapsed wall time on the capture clock.',
    'The publisher used an earlier frame at the slow render’s target.',
    'The capture has no sink receipt for the slow render’s own source.',
]
frames = []
for active, note in enumerate(notes):
    image = Image.new('RGB', (1250, 675), '#f7f9fc')
    draw = ImageDraw.Draw(image)
    draw.text((64, 42), 'Tracing a slow producer render', fill='#182637', font=title)
    draw.text((65, 103), 'Tolglow #387 · Synthetic timing rows · Offline report', fill='#4a6179', font=intro)
    for i, (heading, data) in enumerate(rows):
        top = 168 + i * 112
        fill = '#e9f1ff' if i == active else '#ffffff'
        outline = '#1f4faa' if i == active else '#c6d3e2'
        draw.rounded_rectangle((62, top, 1188, top + 92), radius=13, fill=fill,
                               outline=outline, width=3 if i == active else 1)
        draw.text((87, top + 14), heading, fill='#1f4faa' if i == active else '#263a4d', font=label)
        draw.text((87, top + 47), data, fill='#182637', font=value)
    draw.text((64, 534), f'{active + 1} of 3   {note}', fill='#182637', font=explanation)
    draw.text((64, 595), 'GC overlap, stage wall times, and thread CPU are unknown in this input.',
              fill='#4a6179', font=intro)
    frames.append(image)

frames[0].save(root / 'outliers.gif', save_all=True, append_images=frames[1:],
               duration=[1250, 1400, 1650], loop=0, optimize=True, disposal=2)
