from pathlib import Path
import sys
from PIL import Image, ImageDraw, ImageFont

artifacts = Path(sys.argv[1])
steps = [
    ('Armed for Ember', 'The ordinary cue pad starts the selected recording.', 'armed-desktop.png'),
    ('Saved on the run take', 'Inspect the recorded level, peak and onset by beat.', 'saved-desktop.png'),
    ('Queued launch cancelled', 'The same panel reports why the capture ended.', 'cancelled-desktop.png'),
]
width = 842
background = '#101a28'
screens = []
for _, _, name in steps:
    shot = Image.open(artifacts / name).convert('RGB')
    height = round(shot.height * width / shot.width)
    screens.append(shot.resize((width, height), Image.Resampling.LANCZOS))
frames = []
fonts = Path('/usr/share/fonts/truetype/dejavu')
title_font = ImageFont.truetype(str(fonts / 'DejaVuSans-Bold.ttf'), 26)
caption_font = ImageFont.truetype(str(fonts / 'DejaVuSans.ttf'), 15)
for (title, caption, _), shot in zip(steps, screens):
    frame = Image.new('RGB', (884, max(s.height for s in screens) + 99), background)
    draw = ImageDraw.Draw(frame)
    draw.text((21, 12), title, font=title_font, fill='#f1f5f9')
    draw.text((21, 50), caption, font=caption_font, fill='#b6c6d9')
    frame.paste(shot, (21, 76))
    frames.append(frame)
frames[0].save(artifacts / 'studio-signal-flow.gif', save_all=True, append_images=frames[1:],
               duration=[1900, 2450, 1950], loop=0, optimize=True)
