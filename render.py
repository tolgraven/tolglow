"""Render a comparison from the two capture-only run-take receipts."""
import re
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

root = Path(__file__).resolve().parent
def read(name):
    text = (root / name).read_text().splitlines()[-1]
    frames = re.findall(r':t (\d+\.\d+), :beat [\d.]+, :dmx-hash (-?\d+)', text)
    attempts = set(map(float, re.search(r':attempts \[([^\]]+)\]', text)[1].split()))
    faults = re.search(r':error-count (\d+)', text)
    assert frames and len(attempts) == 2
    return frames, attempts, faults[1] if faults else None

old, times, old_count = read('master.log')
new, again, count = read('candidate.log')
assert old == new and times == again and old_count is None and count == '2'
fonts = Path('/usr/share/fonts/truetype/dejavu')
def font(size, bold=False):
    return ImageFont.truetype(str(fonts / ('DejaVuSans-Bold.ttf' if bold else 'DejaVuSans.ttf')), size)
def chart(n):
    frame = Image.new('RGB', (960, 374), '#141a1e')
    d = ImageDraw.Draw(frame)
    def label(pos, text, size, fill, bold=False):
        d.text(pos, text, fill, font=font(size,bold))
    label((32,24),'Rehearsal render failures',31,'#f2f4f4',True)
    label((32,72),'Five captured show frames  ·  Logical time in milliseconds',18,'#aab6bc')
    x = [84+198*i for i in range(5)]
    d.line((x[0],159,x[-1],159),'#49585e',3)
    for i,(t,_) in enumerate(new[:n]):
        bad=float(t) in times
        c='#ffa671' if bad else '#8cdec3'
        d.ellipse((x[i]-7,152,x[i]+7,166),fill=c)
        d.text((x[i],133),str(int(float(t))),font=font(17,True),fill='#f2f4f4',anchor='ms')
        d.text((x[i],180),'Render failed' if bad else 'Rendered',font=font(16),fill=c,anchor='mt')
    d.line((32,228,928,228),'#354348',1)
    label((32,249),'Returned take status',17,'#aab6bc')
    if n == 5:
        label((32,284),'Before   {}',21,'#d3d9dc')
        label((315,284),f'After   {count} errors  ·  First 250 ms  ·  Last 375 ms',21,'#ffa671',True)
    else:
        label((32,284),'Take in progress',21,'#aab6bc')
    return frame
frames=[chart(i) for i in range(1,6)]
frames[-1].save(root/'take-status.png')
frames[0].save(root/'take-status.gif',save_all=True,append_images=frames[1:],duration=[650,650,650,650,2400],loop=0)
