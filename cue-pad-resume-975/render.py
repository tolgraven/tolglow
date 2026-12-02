#!/usr/bin/env python3
"""Render the recorded cue pad and emitted RGB values side by side."""
import json
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

ROOT = Path(__file__).resolve().parent
WIDTH, HEIGHT = 1280, 730
COLORS = {
    'bg': '#101827', 'panel': '#182337', 'plot': '#142033', 'line': '#36465d',
    'white': '#f2f6fa', 'muted': '#aab9cc', 'output': '#73e3d7', 'pad': '#ff9e77',
    'stopped': '#2c374b', 'staff': '#9eadd2', 'cursor': '#e7dfff',
}
FONT_ROOT = Path('/usr/share/fonts/truetype/dejavu')
FONT = {
    (size, weight): ImageFont.truetype(str(FONT_ROOT / f'DejaVuSans{("-Bold" if weight else "")}.ttf'), size)
    for size in (14, 16, 18, 20, 24, 29, 38) for weight in (False, True)
}


def text(draw, xy, value, size=18, bold=False, color='white', anchor=None):
    draw.text(xy, value, font=FONT[size, bold], fill=COLORS[color], anchor=anchor)


def read_capture(name):
    data = json.loads((ROOT / f'{name}.json').read_text())
    assert len(data['frames']) == 163
    assert all(row['level'] == 4 for row in data['frames'] if row['t-ms'] >= 2000)
    return data


def draw_panel(draw, data, title, x, shown_time):
    rows = data['frames']
    by_time = {row['t-ms']: row for row in rows}
    summary = max(abs(r['emitted'][0] - r['pad'][0]) for r in rows if r['t-ms'] >= 2000)
    draw.rounded_rectangle((x, 143, x + 586, 634), radius=20, fill=COLORS['panel'])
    text(draw, (x + 25, 170), title, 24, True)
    text(draw, (x + 25, 206), data['tolglow'][:10], 16, color='muted')

    left, right, top, bottom = x + 69, x + 555, 272, 475
    to_x = lambda t: left + t / 4050 * (right - left)
    to_y = lambda red: bottom - red * (bottom - top)
    draw.rectangle((left, top, right, bottom), fill=COLORS['plot'])
    draw.rectangle((to_x(1000), top, to_x(2000), bottom), fill=COLORS['stopped'])
    for red in (0, .25, .5, .75, 1):
        y = to_y(red)
        draw.line((left, y, right, y), fill=COLORS['line'])
        text(draw, (left - 9, y), f'{red:.2f}', 14, color='muted', anchor='rm')
    for t, label in ((0, '0'), (1000, '1'), (2000, '2'), (3000, '3'), (4000, '4 s')):
        p = to_x(t)
        if t in (1000, 2000, 3000):
            draw.line((p, top, p, bottom), fill=COLORS['staff'])
        text(draw, (p, bottom + 12), label, 14, color='muted', anchor='mt')
    for t, label in ((1000, 'Stop'), (2000, 'Play'), (3000, 'Wrap')):
        text(draw, (to_x(t), top - 11), label, 14, anchor='mb')
    draw.line([(to_x(row['t-ms']), to_y(row['emitted'][0])) for row in rows], fill=COLORS['output'], width=6)
    draw.line([(to_x(row['t-ms']), to_y(row['pad'][0])) for row in rows], fill=COLORS['pad'], width=3)
    for row in rows[::6]:
        p, y = to_x(row['t-ms']), to_y(row['emitted'][0])
        draw.ellipse((p - 3, y - 3, p + 3, y + 3), outline=COLORS['output'], width=2)

    reading = by_time[shown_time]
    p = to_x(shown_time)
    draw.line((p, top, p, bottom), fill=COLORS['cursor'], width=2)
    for channel, key in (('pad', 'pad'), ('emitted', 'output')):
        y = to_y(reading[channel][0])
        draw.ellipse((p - 5, y - 5, p + 5, y + 5), outline=COLORS[key], width=2)
        x0 = x + (25 if channel == 'pad' else 210)
        rgb = tuple(round(c * 255) for c in reading[channel])
        draw.rounded_rectangle((x0, 534, x0 + 48, 582), radius=8, fill=rgb, outline=COLORS[key], width=2)
        text(draw, (x0 + 61, 547), 'Pad' if channel == 'pad' else 'Emitted', 14, color=key)
        text(draw, (x0 + 61, 570), f"{reading[channel][0]:.4f}", 20, True, anchor='lm')
    error = '<0.0001' if 0 < summary < 0.0001 else f'{summary:.4f}'
    text(draw, (x + 25, 609), f'Largest red error after play  {error}', 16, color='muted', anchor='lm')


def compose(base, fixed, shown_time):
    im = Image.new('RGB', (WIDTH, HEIGHT), COLORS['bg'])
    d = ImageDraw.Draw(im)
    text(d, (36, 28), 'Cue pad after transport resume', 38, True)
    text(d, (37, 80), 'Captured pad and fixture red channel', 20, color='muted')
    text(d, (1244, 57), f'{shown_time / 1000:.3f} s', 29, True, anchor='ra')
    text(d, (1244, 91), 'Committed frame time', 16, color='muted', anchor='ra')
    draw_panel(d, base, 'Master at capture', 36, shown_time)
    draw_panel(d, fixed, 'Wrap-aware keyframes', 658, shown_time)
    text(d, (36, 660), '120 BPM   ·   2 s rising saw   ·   production pad sampler and emitted-color output', 18)
    text(d, (36, 692), 'Governor level 4 after play   ·   samples captured every 25 ms   ·   synthetic pressure, headless runtime',
         16, color='muted')
    return im


def main():
    master = read_capture('baseline')
    candidate = read_capture('candidate')
    assert [r['emitted'] for r in master['frames']] == [r['emitted'] for r in candidate['frames']]
    compose(master, candidate, 2475).save(ROOT / 'cue-pad-resume.png', optimize=True)
    times = sorted({*range(0, 4051, 100), 975, 1975, 2475, 2975, 3025})
    stills = [compose(master, candidate, t).convert('P', palette=Image.Palette.ADAPTIVE, colors=160) for t in times]
    durations = [550 if t in (0, 1000, 2000, 2475, 2975, 3000, 4050) else 95 for t in times]
    stills[0].save(ROOT / 'cue-pad-resume.gif', save_all=True, append_images=stills[1:],
                   duration=durations, loop=0, optimize=True, disposal=2)


if __name__ == '__main__':
    main()
