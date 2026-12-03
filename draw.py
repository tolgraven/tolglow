import json
from PIL import Image, ImageDraw, ImageFont

results = json.load(open("clock-trace.json"))
def font(size, bold=False):
    style = "Bold" if bold else "Regular"
    return ImageFont.truetype(f"/usr/share/fonts/truetype/liberation2/LiberationSans-{style}.ttf", size)

def frame(end):
    image = Image.new("RGB", (830, 420), "#101718")
    d = ImageDraw.Draw(image)
    def label(x,y,t,size=16,color="#c4d2ce",bold=False):
        d.text((x,y),t,font=font(size,bold),fill=color)
    def x(ms): return 89 + ms * 2.92
    def y(beat): return 323 - (beat - 10) * 402
    label(35,21,"Pausing the timeline between clock samples",29,"#eff5ed",True)
    label(35,66,"Display position in beats",16)
    for beat in (10, 10.1, 10.2, 10.3, 10.4):
        yy=y(beat)
        d.line((85,yy,734,yy),fill="#2c3b38")
        label(38,yy-9,f"{beat:.1f}",15)
    for ms in (0,50,100,150,200):
        label(x(ms)-5,333,str(ms),15)
    label(555,365,"Elapsed display time (ms)",15)
    d.line((x(50),130,x(50),326),fill="#b1b8aa",width=1)
    label(x(50)-43,103,"Pause received",15)
    for key,color in (("original","#f6ad73"),("candidate","#70dcc0")):
        vals=[(x(v["ms"]),y(v["beat"])) for v in results[key]["trace"] if v["ms"]<=end]
        if len(vals)>1: d.line(vals,fill=color,width=3)
        if vals:
            xx,yy=vals[-1];d.ellipse((xx-4,yy-4,xx+4,yy+4),fill=color)
    for xx,key,c in ((35,"Previous","#f6ad73"),(167,"Corrected","#70dcc0")):
        d.line((xx,379,xx+21,379),fill=c,width=3)
        label(xx+30,367,key,17,c)
    return image

frame(220).save("pause.png")
frames=[frame(v) for v in range(0,221,10)]
frames[0].save("pause.gif",save_all=True,append_images=frames[1:],duration=[200]+[120]*21+[1500],loop=0,disposal=2)
