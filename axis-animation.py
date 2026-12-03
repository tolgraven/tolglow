import csv
from pathlib import Path
from PIL import Image, ImageDraw, ImageFont
root = Path(__file__).parent
records = list(csv.DictReader((root/'raw-final.csv').open()))
rows = {(r['axis'],r['elapsed_beat']):r for r in records if r['serpentine_wiring']=='true' and r['bpm']=='120'}
fonts = '/usr/share/fonts/truetype/dejavu'
title = ImageFont.truetype(fonts+'/DejaVuSans-Bold.ttf', 23)
label = ImageFont.truetype(fonts+'/DejaVuSans.ttf', 16)
frames = []
for step in range(5):
    image = Image.new('RGB',(682,242),'#141918')
    draw = ImageDraw.Draw(image)
    draw.text((20,16),'Single-axis chases at 120 BPM',font=title,fill='#e6ebe7')
    beat = f'{step + .02:.2f}'
    draw.text((527,21),'Beat '+beat,font=label,fill='#c0d0c8')
    for axis,x in [('column',20),('row',354)]:
        row=rows[axis,beat]
        draw.text((x,65),'Matrix '+axis+'s',font=label,fill='#c0d0c8')
        for field,y,caption in [('source_rgb',116,'Source'),('translated_rgb',160,'Strip')]:
            draw.text((x,y+3),caption,font=label,fill='#e6ebe7')
            for n,cell in enumerate(row[field].split('|')):
                left=x+72+n*40
                draw.rounded_rectangle((left,y,left+33,y+31),radius=4,fill=tuple(map(int,cell.split('/'))),outline='#77877f')
    draw.text((20,211),'Captured RGB bytes · serpentine wiring · in-memory output',font=label,fill='#a8b7ae')
    frames.append(image)
frames[0].save(root/'dominant-axis.gif',save_all=True,append_images=frames[1:],duration=500,loop=0,disposal=2)
