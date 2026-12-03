import json
import os
from pathlib import Path
import sys
from PIL import Image, ImageDraw, ImageFont

capture, output = map(Path, sys.argv[1:3])
fonts = Path('/usr/share/fonts/truetype/dejavu')
ink, muted, accent = '#f1f5f9', '#b6c6d9', '#8ee2ef'
background, card, border = '#101a28', '#172638', '#385069'


def font(size, bold=False):
    return ImageFont.truetype(str(fonts / ('DejaVuSans-Bold.ttf' if bold else 'DejaVuSans.ttf')), size)


def image(path, width):
    picture = Image.open(capture / (path + '.png')).convert('RGB')
    # Keep the sticky application chrome out of the evidence for the tall panels.
    covered_top = 44 if path in {'02-dmx-spans', '04-repatched-spans'} else 0
    if covered_top:
        picture = picture.crop((0, covered_top, picture.width, picture.height))
    return picture.resize((width, round(picture.height * width / picture.width)), Image.Resampling.LANCZOS)


reference = json.loads((capture / 'expected-spans.json').read_text())
report = reference['report']
picture = image('02-dmx-spans', 1138)
poster = Image.new('RGB', (1186, picture.height + 214), background)
draw = ImageDraw.Draw(poster)
draw.text((24, 17), 'Fixture translation preview', fill=ink, font=font(28, True))
subtitle = ('Demo source export · Wash steps v1 · Demo target rig' if os.getenv('TOL883_DEMO_LABELS') == '1'
            else '2023 Gig export · Wash steps v1 · Showcase target rig')
draw.text((24, 57), subtitle, fill=muted, font=font(15))
poster.paste(picture, (24, 88))
for index, row in enumerate(report):
    left, top = 24 + index * 382, 102 + picture.height
    draw.rounded_rectangle((left, top, left + 374, top + 81), radius=9, fill=card, outline=border)
    draw.text((left + 14, top + 11), f"{row['source-id']} → {row['target-layout-id']}", fill=ink, font=font(18, True))
    span = row['dmx-spans'][0]
    draw.text((left + 14, top + 47), f"{row['target-total']} pixels · Universe {span['universe']} · {span['start']}–{span['end']}",
              fill=accent, font=font(15))
draw.text((24, picture.height + 192), 'Read-only preview from the installed patch', font=font(13), fill=muted)
poster.save(output / 'fixture-translation-still.png', optimize=True)

steps = [
    ('Select the pinned cue', 'Source export pins Wash steps and its effect at version 1.', '01-pinned-cue'),
    ('Inspect the assignments', 'The existing tubes show their occupied one-based DMX spans.', '02-dmx-spans'),
    ('Recheck a patched head', 'After a REPL repatch, the open tab invalidates the old spans and refreshes the report.', '04-repatched-spans'),
    ('Read a refusal', 'The position-dependent cue cannot translate to these blocks.', '03-refused-cue'),
]
shots = [image(path, 956) for _, _, path in steps]
height = max(shot.height for shot in shots) + 115
frames = []
for (title, description, _), shot in zip(steps, shots):
    frame = Image.new('RGB', (1000, height), background)
    draw = ImageDraw.Draw(frame)
    draw.text((22, 14), title, fill=ink, font=font(25, True))
    draw.text((22, 53), description, fill=muted, font=font(15))
    frame.paste(shot, (22, 82))
    frames.append(frame)
frames[0].save(output / 'fixture-translation.gif', save_all=True, append_images=frames[1:],
               duration=[1850, 2450, 2450, 2100], loop=0, optimize=True)
