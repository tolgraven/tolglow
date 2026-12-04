import json
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

root = Path(__file__).resolve().parent
receipt = json.loads((root / 'capture.json').read_text())
assert receipt['output'] == 'preview'
assert receipt['bundle'] == 'cda094eabadbfab02904c9fccfb41fa67f1d5310d4970b77c490914da1a8c347'
assert receipt['acknowledgementOrders'] == ['projection first', 'HTTP first']
assert receipt['deduplicated'] and not receipt['pageErrors']
by_name = {item['image'].removesuffix('.png'): item for item in receipt['captures']}

aborted = by_name['01-connection-loss']
assert aborted['band'] == 'low-mid' and not aborted['pending'] and not aborted['applyDisabled']
assert 'bass' in aborted['ownerBand'] and 'not confirmed' in aborted['alert']
projection_first = by_name['02-projection-first']
assert projection_first['band'] == 'full' and 'low-mid' in projection_first['ownerBand']
assert projection_first['pending'] and projection_first['applyDisabled']
retained = by_name['03-newer-edit-retained']
assert retained['band'] == 'full' and 'low-mid' in retained['ownerBand']
assert not retained['pending'] and not retained['applyDisabled']
assert 'Invalid audio LFO' in by_name['04-owner-refusal']['alert']
ack_first = by_name['05-acknowledgement-first']
assert ack_first['projectedMorph'] == '4/3 beats' and ack_first['morph'] == '2 bars'
assert ack_first['pending'] and ack_first['applyDisabled']
confirmed = by_name['06-projection-confirmed']
assert confirmed['releasedProjections'] > 0 and confirmed['morph'] == '2 bars'
assert not confirmed['pending'] and not confirmed['applyDisabled']

labels = {
    '01-connection-loss': ('The edit remains available for retry', 'Preview-only fixture · Simulated connection loss'),
    '02-projection-first': ('The owner projection arrives while Apply is pending', 'Preview-only fixture · Simulated HTTP delay · Newer Full edit visible'),
    '03-newer-edit-retained': ('Acknowledgement leaves the newer edit in place', 'Preview-only fixture · Simulated HTTP delay ended · Full can still be applied'),
    '04-owner-refusal': ('The show refuses Apply and the edit stays visible', 'Preview-only fixture · Simulated invalid command sent to the real owner'),
    '05-acknowledgement-first': ('Accepted Apply waits for the owner projection', 'Preview-only fixture · Simulated WebSocket delay · Apply remains disabled'),
    '06-projection-confirmed': ('The projection confirms Apply', 'Preview-only fixture · Simulated WebSocket delay ended · Two bars confirmed'),
}
background = '#151b14'
foreground = '#ecf0e8'
secondary = '#bfd0b5'
font = ImageFont.truetype('/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf', 23)
meta = ImageFont.truetype('/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf', 15)
framed = {}
for name, (title, subtitle) in labels.items():
    with Image.open(root / (name + '.png')) as source:
        still = source.convert('RGB')
    image = Image.new('RGB', (still.width + 24, still.height + 79), background)
    image.paste(still, (12, 66))
    draw = ImageDraw.Draw(image)
    draw.text((16, 8), title, font=font, fill=foreground)
    draw.text((17, 40), subtitle, font=meta, fill=secondary)
    assert draw.textbbox((16, 8), title, font=font)[2] < image.width
    framed[name] = image

framed['01-connection-loss'].save(root / 'draft-retained.png')
first, second = framed['05-acknowledgement-first'], framed['06-projection-confirmed']
contact = Image.new('RGB', (max(first.width, second.width), first.height + second.height + 6), background)
contact.paste(first, (0, 0))
contact.paste(second, (0, first.height + 6))
contact.save(root / 'apply-confirmation.png')

stills = [framed[name] for name in (
    '01-connection-loss', '02-projection-first', '03-newer-edit-retained', '05-acknowledgement-first', '06-projection-confirmed'
)]
width, height = max(still.width for still in stills), max(still.height for still in stills)
frames = []
for still in stills:
    frame = Image.new('RGB', (width, height), background)
    frame.paste(still, (0, 0))
    frames.append(frame.convert('P', palette=Image.Palette.ADAPTIVE))
frames[0].save(root / 'apply-replay.gif', save_all=True, append_images=frames[1:],
               duration=[1600, 1550, 1500, 1550, 1400], loop=0, disposal=2, optimize=True)
