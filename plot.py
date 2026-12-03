from pathlib import Path
import json
from PIL import Image, ImageDraw, ImageFont
F=Path(__file__).parent
rows=json.loads((F/'result.json').read_text())[:2]
font='/usr/share/fonts/truetype/dejavu/DejaVuSans'
def face(size,bold=False): return ImageFont.truetype(font+('-Bold' if bold else '')+'.ttf',size)
def picture(until):
    im=Image.new('RGB',(812,348),'#121b24'); d=ImageDraw.Draw(im)
    d.text((25,15),'When does frame 5 see the unsubscribe?',font=face(26,True),fill='#f4f6fa')
    d.text((26,56),'Measured loopback WebSocket delivery · 600 ms injected server delay',font=face(15),fill='#bac7d5')
    left,right=153,778
    def x(ms): return round(left+(right-left)*ms/800)
    for k,row in enumerate(rows):
        events=row['events']
        start=next(e['ms'] for e in events if e['action']=='unsubscribe arrived')
        applied=next(e['ms'] for e in events if e['action']=='unsubscribe applied')-start
        frame=next(e for e in events if e['action']=='received' and e['frame']==5)
        when=frame['ms']-start
        y=138+104*k
        d.text((27,y-11),['Original test','Updated test'][k],font=face(15,True),fill='#f1f5fa')
        d.line((left,y,right,y),fill='#425562',width=2)
        d.line((left,y,x(min(until,applied)),y),fill='#748a9f',width=5)
        if until>=applied:
            xp=x(applied); d.line((xp,y-7,xp,y+7),fill='#a8bfd5',width=2)
            d.text((xp-6,y-30),'Applied',anchor='ma',font=face(13),fill='#bac7d5')
        if until>=when:
            xp=x(when); col='#ffad81' if k==0 else '#74ddbb'
            d.ellipse((xp-5,y-5,xp+5,y+5), fill=col)
            label=f"Frame 5 · {when} ms · {frame['queries']} {'query' if frame['queries']==1 else 'queries'}"
            d.text((xp if k==0 else xp+32,y+12),label,anchor='la' if k==0 else 'ra',font=face(14,True),fill=col)
    for tick in [0,200,400,600,800]:
        d.text((x(tick),291),str(tick),anchor='ma',font=face(13),fill='#9fb0c2')
    d.text((left,315),'Milliseconds since the server received the unsubscribe request',font=face(14),fill='#c1cfdb')
    return im
picture(800).save(F/'unsubscribe.png')
frames=[picture(t) for t in range(0,821,20)]
frames[0].save(F/'unsubscribe.gif',save_all=True,append_images=frames[1:],duration=[70]*(len(frames)-1)+[1600],loop=0,optimize=True)
