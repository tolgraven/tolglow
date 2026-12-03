"""Turn an owner-runtime replay trace into a still and a short GIF."""

import json
from functools import lru_cache
from pathlib import Path
import sys

from PIL import Image, ImageDraw, ImageFont


SIZE = (980, 478)
FONT_ROOT = Path('/usr/share/fonts/truetype')
BG = '#10151e'
PANEL = '#171e2a'
BORDER = '#283444'
RAIL = '#344153'
WHITE = '#f3f6fb'
MUTED = '#a4b4c8'
SOFT = '#8092a8'
BLUE = '#78ccff'
AMBER = '#ffcb82'
GREEN = '#a4e8a8'


@lru_cache(maxsize=None)
def font(size, face):
    paths = {
        'regular': 'open-sans/OpenSans-Regular.ttf',
        'bold': 'open-sans/OpenSans-Bold.ttf',
        'mono': 'dejavu/DejaVuSansMono.ttf',
    }
    return ImageFont.truetype(str(FONT_ROOT / paths[face]), size)


def text(draw, xy, value, size=15, color=WHITE, face='regular', anchor='lt'):
    draw.text(xy, value, font=font(size, face), fill=color, anchor=anchor)


def beat_x(beat):
    return round(168 + (beat - 3.55) * (744 / 4.90))


def diamond(draw, x, y, radius, color):
    draw.polygon(((x, y - radius), (x + radius, y), (x, y + radius), (x - radius, y)), fill=color)


def build_frame(trace, row=None):
    rows = trace['rows']
    by_stage = {entry['stage']: entry for entry in rows}
    target = trace['posted']['due-beats'][0]
    actual = by_stage['fired']['instances'][0]['started-at-beat']
    end_count = len(rows[-1]['instances'])
    fired = row is None or bool(row['instances'])
    step = row['stage'] if row else None
    nudge = step in {'backward-nudge', 'second-nudge'}

    image = Image.new('RGB', SIZE, BG)
    draw = ImageDraw.Draw(image)
    text(draw, (26, 22), 'A next-bar cue survives a Link nudge', 35, face='bold')
    text(draw, (28, 73), 'Tolglow owner replay with injected Ableton Link statuses', 18, MUTED)

    draw.rounded_rectangle((24, 112, 955, 322), 16, fill=PANEL, outline=BORDER, width=1)
    text(draw, (44, 131), 'MUSICAL BEAT', 13, MUTED, 'bold')
    text(draw, (931, 131), f"{rows[0]['transport']['meter']['beats-per-bar']}/4  •  {rows[0]['transport']['bpm']:.0f} BPM",
         13, MUTED, 'mono', 'rt')
    for beat in range(4, 9):
        x = beat_x(beat)
        bar_line = beat in (4, 8)
        color = AMBER if beat == 4 else BLUE if beat == 8 else SOFT
        text(draw, (x, 154), str(beat), 19, color, 'mono', 'mt')
        draw.line((x, 179, x, 277), fill='#455467' if bar_line else BORDER, width=2 if bar_line else 1)
    for y, label in ((179, ''), (216, 'SCHEDULED'), (258, 'FIRED')):
        draw.line((beat_x(3.55), y, beat_x(8.45), y), fill=RAIL)
        if label:
            text(draw, (44, y), label, 13, MUTED, 'bold', 'lm')

    if row:
        x = beat_x(row['transport']['beat'])
        playhead = AMBER if nudge else WHITE
        draw.line((x, 180, x, 277), fill=SOFT)
        draw.polygon(((x - 6, 177), (x + 6, 177), (x, 186)), fill=playhead)

    diamond(draw, beat_x(target), 216, 8, BLUE)
    text(draw, (beat_x(target) - 16, 215), f'{target:.2f}', 17, BLUE, 'mono', 'rm')
    if fired:
        x = beat_x(actual)
        draw.ellipse((x - 7, 251, x + 7, 265), fill=GREEN)
        text(draw, (x - 16, 257), f'{actual:.2f}', 17, GREEN, 'mono', 'rm')

    status_color = AMBER if nudge else WHITE
    if row:
        action = {
            'scheduled': 'Cue queued',
            'backward-nudge': 'Link nudges back across beat 4',
            'recross-beat-four': 'Transport crosses beat 4 again',
            'rolling': 'Cue remains pending',
            'before-target': 'Approaching the next bar',
            'fired': 'Cue fires on the crossing frame',
            'second-nudge': 'Link nudges back across beat 8',
            'recross-beat-eight': 'Transport crosses beat 8 again',
        }[step]
        text(draw, (44, 295), action, 15, status_color, 'bold', 'lm')
        text(draw, (931, 295), f"PLAYHEAD  {row['transport']['beat']:.2f}", 15, status_color, 'mono', 'rm')
    else:
        text(draw, (44, 295), f'The first owner tick across the target was at beat {actual:.2f}.', 15, MUTED, anchor='lm')

    draw.rounded_rectangle((24, 335, 483, 435), 13, fill=PANEL,
                           outline=AMBER if step == 'backward-nudge' else BORDER)
    draw.rounded_rectangle((496, 335, 955, 435), 13, fill=PANEL,
                           outline=GREEN if step in {'fired', 'recross-beat-eight'} else BORDER)
    text(draw, (44, 350), '¼-BEAT NUDGE ACROSS BEAT 4', 13, AMBER, 'bold')
    before_nudge = by_stage['scheduled']['transport']['beat']
    after_nudge = by_stage['backward-nudge']['transport']['beat']
    recross = by_stage['recross-beat-four']['transport']['beat']
    text(draw, (44, 375), f'{before_nudge:.2f}  →  {after_nudge:.2f}  →  {recross:.2f}', 21, WHITE, 'mono')
    text(draw, (44, 408), f'Cue stays scheduled for beat {target:.2f}.', 15, MUTED)

    text(draw, (516, 350), 'CUE LAUNCHES', 13, GREEN if fired else BLUE, 'bold')
    launches = len(row['instances']) if row else end_count
    dimmer = row['artdmx-dimmer'] if row else rows[-1]['artdmx-dimmer']
    dimmer_text = str(dimmer) if row else f"{rows[0]['artdmx-dimmer']} → {dimmer}"
    text(draw, (516, 375), f'{launches}     ArtDmx  {dimmer_text}', 21, WHITE, 'mono')
    detail = 'One launch after beat 8 is crossed again.' if row is None or step == 'recross-beat-eight' else (
        'The wash is active.' if fired else 'The wash is waiting for its target.')
    text(draw, (516, 408), detail, 15, MUTED)

    footer = f"Tolglow {trace['tolglow'][:12]}  ·  Afterglow {trace['afterglow'][:12]}  ·  In-memory ArtDmx capture"
    text(draw, (26, 452), footer, 13, SOFT, 'mono')
    return image


def render(trace_path):
    trace = json.loads(trace_path.read_text())
    still = build_frame(trace)
    still.save(trace_path.with_name('link-nudge-replay.png'), optimize=True)
    frames = [build_frame(trace, row) for row in trace['rows']]
    frames.append(still)
    frames[0].save(trace_path.with_name('link-nudge-replay.gif'), save_all=True, append_images=frames[1:],
                   duration=[620, 900, 600, 220, 220, 220, 420, 820, 600, 680, 1250], loop=0, optimize=True)


if __name__ == '__main__':
    render(Path(sys.argv[1]))
