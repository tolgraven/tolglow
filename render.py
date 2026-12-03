"""Draw the captured Arrangement clip start/end beats and the HTTP receipt."""
import json
from pathlib import Path
from PIL import Image, ImageDraw, ImageFont

def font(size, bold=False):
    family = 'DejaVuSans-Bold.ttf' if bold else 'DejaVuSans.ttf'
    return ImageFont.truetype('/usr/share/fonts/truetype/dejavu/' + family, size)

def frame(item, title):
    image = Image.new('RGB', (840, 338), '#111814')
    draw = ImageDraw.Draw(image)
    draw.text((30, 20), 'Arrangement placement', fill='#f1f1e7', font=font(28, True))
    draw.text((30, 64), 'Companion loopback test  ·  simulated Live Set', font=font(16), fill='#bfcec6')
    placed = item['added'][0]
    origin = item['at']
    def beat_x(beat):
        return round(153 + (beat - origin) * 89)
    for y, label, end, color in [(128, 'Requested', origin + 5.375, '#b8cdbb'),
                                 (189, 'Read back', placed['end_time'], '#82c7aa')]:
        draw.text((30,y), label, font=font(17), fill='#dee6dc')
        draw.rounded_rectangle((beat_x(origin),y+1,beat_x(end),y+23),radius=3,fill=color)
        draw.text((beat_x(end)+7,y+1), f'{end-origin:g} beats', font=font(15), fill='#e8eee8')
    draw.line((153,111,153,220), fill='#b2c0af')
    draw.text((153,228), f'Song beat {origin:g}', fill='#a4b8aa', font=font(14))
    color = '#b7eccf' if item['status']=='executed' else '#f0ce99'
    draw.text((30,280), title, fill='#d1d9cb', font=font(19))
    draw.text((510,280), 'Receipt   '+item['status'], fill=color, font=font(18,True))
    return image

corrected=json.loads(Path('after.json').read_text())
frames=[frame(item, 'One write, including retry') for item in corrected]
frames[1].save('shortened-copy.png')
frames[0].save('span-replay.gif',save_all=True,append_images=frames[1:],duration=1900,loop=0,disposal=2)
