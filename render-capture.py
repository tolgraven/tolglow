import csv
import sys
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

root = Path(__file__).parent
capture = list(csv.DictReader((root / 'capture.csv').open()))
revision, pair = sys.argv[1:3]
fonts = Path('/usr/share/fonts/truetype/dejavu')
title = ImageFont.truetype(str(fonts / 'DejaVuSans-Bold.ttf'), 32)
section = ImageFont.truetype(str(fonts / 'DejaVuSans-Bold.ttf'), 21)
body = ImageFont.truetype(str(fonts / 'DejaVuSans.ttf'), 16)
small = ImageFont.truetype(str(fonts / 'DejaVuSans.ttf'), 14)
mono = ImageFont.truetype(str(fonts / 'DejaVuSansMono.ttf'), 23)
ink, muted, green, warning = '#e6ebe7', '#b0bdb4', '#b1d49f', '#f09364'


def paint(row):
    canvas = Image.new('RGB', (1140, 575), '#141918')
    draw = ImageDraw.Draw(canvas)

    def text(x, y, value, font=body, color=ink):
        draw.text((x, y), value, font=font, fill=color)

    def box(x, y, width, height):
        draw.rounded_rectangle((x, y, x + width, y + height), radius=10, fill='#1d2622', outline='#46554c')

    def motion(y, axis, limit):
        measured = float(row[f'commanded_{axis}'])
        left, right = 594, 1060
        text(left, y, f'{axis.title()} {measured:+.2f}°', section)
        draw.line((left, y + 42, right, y + 42), fill='#617366', width=3)
        middle = (left + right) // 2
        for x in (left, middle, right):
            draw.line((x, y + 37, x, y + 47), fill='#617366', width=2)
        pos = left + round((measured + limit) / (2 * limit) * (right - left))
        draw.ellipse((pos - 6, y + 36, pos + 6, y + 48), fill=green)
        text(left, y + 53, f'−{limit}°', small, muted)
        text(right - 35, y + 53, f'+{limit}°', small, muted)
        text(left + 125, y + 53, f'DMX coarse / fine  {row[f"{axis}_coarse"]} / {row[f"{axis}_fine"]}', small)

    case = {'center': 'Reachable center', 'outside-upper': 'Positive limit', 'outside-lower': 'Negative limit'}[row['case']]
    reachable = row['reachable'] == 'true'
    text(46, 30, 'Unreachable aim stays authored', title)
    text(48, 75, 'The same owner command keeps the world point and bounds the packed pan and tilt channels.', body, muted)
    text(48, 115, case, section)
    text(850, 117, 'Owner command accepted', body, green)

    box(46, 159, 489, 285)
    box(570, 159, 520, 285)
    text(68, 179, 'Requested aim', section)
    text(68, 219, f'[{float(row["x"]):g}  {float(row["y"]):g}  {float(row["z"]):g}] m', mono)
    text(68, 265, f'Pan {float(row["requested_pan"]):+.2f}°', body)
    text(68, 298, f'Tilt {float(row["requested_tilt"]):+.2f}°', body)
    text(68, 349, 'Point within calibrated range' if reachable else 'Candidate report marks point unreachable', body, green if reachable else warning)
    text(68, 385, 'Footprint available' if not row['footprint_reason'] else 'Footprint alternative refused', small, muted)

    text(594, 179, 'Packed position commands', section)
    motion(220, 'pan', 15)
    motion(327, 'tilt', 25)
    text(50, 469, f'Preserve beam angle capture · Requested zoom 50° · Target limit 35° · Zoom byte {row["zoom"]}', body)
    text(50, 501, f'Adjacent look unchanged · RGB bytes {row["other_r"]} / {row["other_g"]} / {row["other_b"]}', small, muted)
    text(50, 537, f'Tolglow {revision[:7]} / Afterglow {pair[:7]} · Memory capture · Calibrated angle decoded from DMX', small, muted)
    return canvas


frames = [(row['case'], paint(row)) for row in capture]
next(image for name, image in frames if name == 'outside-upper').save(root / 'unreachable-aim.png', optimize=True)
frames[0][1].save(root / 'unreachable-aim.gif', save_all=True, append_images=[im for _, im in frames[1:]],
                  duration=[1400, 2200, 2200], loop=0, optimize=True)
