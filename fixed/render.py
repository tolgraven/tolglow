from pathlib import Path
import re
import sys
from PIL import Image, ImageDraw, ImageFont

def trace(path):
    line = next(s for s in Path(path).read_text().splitlines() if s.startswith('{:scenario :retune-release-before,'))
    steps = re.findall(r':step :(\S+), :ms (\d+), :dimmer \[(\d+) (\d+)\]', line)
    return [(step, int(ms), int(a), int(b)) for step, ms, a, b in steps]

def font(sz, bold=False):
    return ImageFont.truetype('/usr/share/fonts/truetype/dejavu/DejaVuSans' + ('-Bold' if bold else '') + '.ttf',sz)

prior, revised = map(trace,sys.argv[1:3])
assert len(prior)==len(revised)==6 and [s[:2] for s in prior]==[s[:2] for s in revised]
events={'before':'Two fixtures lit','press':'Pad down · launch queued','publish':'Cue redefined as a blackout','release':'Pad up','beat':'Scheduled beat arrives','later':'After the beat'}
bg='#101819'; fg='#edf5ee'; quiet='#b2c2b9'
def frame(k):
    im=Image.new('RGB',(800,418),bg); d=ImageDraw.Draw(im)
    d.text((30,20),'Pad released before the scheduled beat',font=font(29,True),fill=fg)
    d.text((32,66),'Scripted Push 3 gesture   /   Captured DMX dimmer bytes',font=font(16),fill=quiet)
    d.line((32,102,768,102),fill='#34433d')
    for row,(name,data) in enumerate([('Before fix',prior),('With fix',revised)]):
        y=146+row*75
        d.text((32,y+4),name,font=font(20,True),fill=fg)
        for col,val in enumerate(data[k][2:]):
            x=230+col*290
            d.rounded_rectangle((x,y,x+170,y+32),radius=6,fill='#26352e')
            if val:
                d.rounded_rectangle((x,y,x+round(170*val/255),y+32),radius=6,fill='#80c7a6')
            d.text((x+182,y+4),str(val),font=font(19,True),fill=fg)
    for x,label in [(230,'Target fixture'),(520,'Other fixture')]:
        d.text((x,113),label,font=font(16),fill=quiet)
    step,ms,_,_=revised[k]
    d.line((32,284,768,284),fill='#34433d')
    d.text((32,301),events[step],font=font(22,True),fill=fg)
    d.text((768,301),str(ms)+' ms',font=font(21),fill=quiet,anchor='ra')
    for i,(_,t,_,_) in enumerate(revised):
        x=42+round(710*t/750)
        if i: d.line((px,365,x,365),fill='#7caf98' if i<=k else '#41574b',width=3)
        r=7 if i==k else 4; d.ellipse((x-r,365-r,x+r,365+r),fill='#cce8b6' if i<=k else '#53675b')
        px=x
    d.text((32,389),'120 BPM   ·   One-beat launch grid   ·   Output range 0–255',font=font(14),fill=quiet)
    return im

frames=[frame(i) for i in range(len(prior))]
out=Path(sys.argv[3])
frames[-1].save(out/'pad-release.png')
frames[0].save(out/'pad-release.gif',save_all=True,append_images=frames[1:],duration=[650,900,1100,900,1500,1300],loop=0,disposal=2)
