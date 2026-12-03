#!/usr/bin/env python3
from pathlib import Path
from PIL import Image, ImageChops, ImageDraw, ImageFont

HERE = Path(__file__).resolve().parent
PAPER = '#111c27'
LIGHT = '#eef4f7'
SECONDARY = '#c4d2dd'
FONT_DIR = Path('/usr/share/fonts/truetype/dejavu')

def font(size, bold=False):
    return ImageFont.truetype(str(FONT_DIR / ('DejaVuSans-Bold.ttf' if bold else 'DejaVuSans.ttf')), size)

def load(name):
    return Image.open(HERE / (name + '.png')).convert('RGB')

def differences(a, b):
    delta = ImageChops.difference(a, b)
    changed = sum(row != (0, 0, 0) for row in delta.get_flattened_data())
    return {'changed_pixels': changed, 'maximum_channel_difference': max(hi for _, hi in delta.getextrema())}

reference = load('reference')
ordinary = load('ordinary')
worker = load('worker')
direct = load('direct')
cut = load('worker-cut')
for name, canvas in [('ordinary', ordinary), ('direct', direct), ('worker', worker), ('worker hard cut', cut)]:
    print(name, differences(reference, canvas))
assert differences(reference, ordinary)['changed_pixels'] > 0
assert differences(reference, direct)['changed_pixels'] == 0
assert differences(reference, worker)['changed_pixels'] == 0
assert differences(worker, cut)['changed_pixels'] > 0

still = Image.new('RGB', (1488, 598), PAPER)
draw = ImageDraw.Draw(still)
draw.text((24, 21), 'Room diffuser output', font=font(36, True), fill=LIGHT)
draw.text((25, 77), 'Two layouts, 173 independently lit pixels, same captured show frame', font=font(20), fill=SECONDARY)
for x, image, label in [(24, ordinary, 'Baseline · 128 projected pixel rows'),
                        (750, worker, 'Packed Room worker · 173 projected pixels')]:
    draw.text((x, 129), label, font=font(23, True), fill=LIGHT)
    still.paste(image, (x, 159))
still.save(HERE / 'comparison.png', optimize=True)


def slide(image, title):
    frame = Image.new('RGB', (760, 522), PAPER)
    draw = ImageDraw.Draw(frame)
    draw.text((20, 17), title, font=font(23, True), fill=LIGHT)
    draw.text((20, 56), 'Identical rig, camera and quality', font=font(17), fill=SECONDARY)
    frame.paste(image, (20, 82))
    return frame

sequence = [slide(ordinary, 'Baseline · 128 projected pixel rows'),
            slide(worker, 'Packed Room worker · the complete 173-pixel frame'),
            slide(cut, 'Packed Room worker · hard cut after resume')]
sequence[0].save(HERE / 'comparison.gif', save_all=True, append_images=sequence[1:],
                 duration=[1700, 2200, 1750], loop=0, optimize=True)
