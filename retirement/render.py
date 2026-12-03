import json
from pathlib import Path
import sys

from PIL import Image, ImageDraw, ImageFont

source = Path(sys.argv[1])
lanes = ('base', 'fixed')
observations = {
    lane: next(row['frames'] for row in json.loads((source / f'{lane}-wire.json').read_text())['devices']
               if row['device'] == 'push-2')
    for lane in lanes
}
steps = [
    ('old-hold', 'Hold Ember and touch its encoder'),
    ('new-press', 'After a remote cancel, press Pearl with Shift held'),
    ('old-lifts', 'Lift Ember’s pad and encoder'),
    ('new-edit', 'Touch and turn Pearl’s encoder'),
    ('new-launch', 'Release Pearl’s pad'),
]
labels = {'base': 'Before', 'fixed': 'With the fix'}
colors = {'bg': '#12171f', 'text': '#f0f3f6', 'note': '#b3c2d0', 'blue': '#9cd9df', 'border': '#4c5a68'}
fonts = Path('/usr/share/fonts/truetype/dejavu')
heading = ImageFont.truetype(str(fonts / 'DejaVuSans-Bold.ttf'), 27)
label = ImageFont.truetype(str(fonts / 'DejaVuSans.ttf'), 19)
caption = ImageFont.truetype(str(fonts / 'DejaVuSansMono.ttf'), 15)


def commands(frame):
    ops = frame['commands']
    if not ops:
        return 'No show command'
    owner_actions = {'open': 'Stage open', 'begin': 'Edit begin', 'sample': 'Edit sample',
                     'launch': 'Launch', 'cancel': 'Cancel', 'end': 'Edit end'}
    formatted = ', '.join(f"{owner_actions.get(op['op'], op['op'])} {op['status']}" for op in ops)
    if frame['live']:
        live = frame['live'][-1]
        if 'level' in live['params']:
            formatted += f"  |  {live['cue-id'].title()} running at {live['params']['level']}"
    return formatted


def render(index):
    action, description = steps[index]
    canvas = Image.new('RGB', (1008, 552), colors['bg'])
    draw = ImageDraw.Draw(canvas)
    draw.text((24, 16), 'Push 2  ·  Virtual MIDI and captured display', fill=colors['blue'], font=label)
    draw.text((24, 47), description, fill=colors['text'], font=heading)
    for lane, top in zip(lanes, (98, 318)):
        frame = observations[lane][index]
        assert frame['action'] == action
        draw.text((24, top - 7), labels[lane], fill=colors['note'], font=label)
        captured = Image.open(source / f'{lane}-{action}.png').convert('RGB')
        assert captured.size == (960, 160)
        canvas.paste(captured, (24, top + 23))
        draw.rectangle((23, top + 22, 984, top + 183), outline=colors['border'])
        draw.text((24, top + 192), commands(frame), fill=colors['text'], font=caption)
    return canvas


frames = [render(index) for index in range(len(steps))]
assert observations['base'][1]['commands'] == []
assert observations['fixed'][1]['commands'][0]['op'] == 'open'
assert observations['fixed'][2]['commands'] == []
assert observations['fixed'][-1]['live'] == [{'cue-id': 'pearl', 'params': {'level': 0.375}}]
frames[1].save(source / 'new-staged-pad.png', optimize=True)
frames[0].save(source / 'push-stage-release-recovery.gif', save_all=True, append_images=frames[1:],
               duration=[800, 1700, 1150, 1150, 1400], loop=0, disposal=2, optimize=True)
