from pathlib import Path
import json
from PIL import Image, ImageDraw, ImageFont

folder = Path(__file__).parent
before = json.loads((folder / "baseline.json").read_text())
capture = json.loads((folder / "receipt.json").read_text())
assert capture["owner"] == capture["example"]
actual = capture["owner"]
fonts = Path("/usr/share/fonts/truetype/dejavu")
def font(size, family="DejaVuSans"):
    return ImageFont.truetype(str(fonts / (family + ".ttf")), size)

def panel(index):
    image = Image.new("RGB", (1024, 478), "#152021")
    draw = ImageDraw.Draw(image)
    draw.text((34, 24), "Reading the schedule observation", font=font(32,"DejaVuSans-Bold"), fill="#ecf1e7")
    draw.text((35, 75), "Published column order from the show owner", font=font(19), fill="#a9c5bc")
    headings = {"upcoming": "Upcoming events", "ramps": "Active ramps", "recent": "Recent outcomes"}
    for i, (table, title) in enumerate(headings.items()):
        y = 132 + 107 * i
        draw.line((35, y-15, 987, y-15), fill="#42544f")
        active = index == i or index == 3
        draw.text((35, y), title, font=font(20, "DejaVuSans-Bold"), fill="#8cdac2" if active else "#abc0b7")
        draw.text((35, y+33), "   ".join(actual[table]), font=font(19,"DejaVuSansMono"), fill="#e1ece4" if active else "#8da69c")
        if active:
            if table == "upcoming":
                note = "The earlier example also listed " + ", ".join(x for x in before[table] if x not in actual[table]) + "."
            elif table == "ramps":
                note = "end_ms holds the endpoint of a timed ramp. A beat-based ramp leaves it null."
            else:
                note = "Rows can omit the trailing code when the owner supplies only a reason."
            draw.text((35,y+65), note, font=font(16), fill="#adbbb4")
    return image

frames = [panel(i) for i in range(4)]
frames[-1].save(folder / "schedule-columns.png")
frames[0].save(folder / "schedule-columns.gif", save_all=True, append_images=frames[1:], duration=[1500,1700,1700,2700], loop=0)
