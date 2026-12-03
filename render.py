from pathlib import Path
import json
from PIL import Image, ImageDraw, ImageFont

root = Path(__file__).parent
data = json.loads((root / "receipt.json").read_text())
fonts = Path("/usr/share/fonts/truetype/dejavu")
def face(size, name="DejaVuSans"):
    return ImageFont.truetype(str(fonts / (name + ".ttf")), size)

rows = [
    ("Observed in the cue registry", data["cue"], data["alias"]),
    ("Launched from that observation", data["launch"]["status"], "The show owner accepted the cue."),
    ("Removed from the show", data["removal"]["status"], "The catalog entry was deleted."),
    ("Tried the same observed cue again", data["after-removal"]["errors"][0]["reason"],
     "The owner rejected the retired cue reference."),
]
def panel(visible):
    image = Image.new("RGB", (880, 551), "#182021")
    draw = ImageDraw.Draw(image)
    draw.text((34, 23), "Cue references after a show edit", font=face(33, "DejaVuSans-Bold"), fill="#f2f1e7")
    draw.text((36, 73), "Recorded from a running test show with output captured in memory", font=face(18), fill="#a9bbb7")
    for index, (label, value, detail) in enumerate(rows[:visible]):
        y = 124 + index * 99
        draw.line((35, y, 845, y), fill="#45514e")
        draw.text((36, y + 15), label, font=face(21), fill="#f2f1e7")
        draw.text((36, y + 51), detail, font=face(17, "DejaVuSansMono") if index == 0 else face(17), fill="#b9c9c4")
        draw.text((843, y + 16), value, font=face(21, "DejaVuSansMono-Bold"), anchor="ra",
                  fill="#f3bd82" if index == 3 else "#82dac1")
    return image

screens = [panel(index) for index in range(1, 5)]
screens[-1].save(root / "observed-cue.png")
screens[0].save(root / "observed-cue.gif", save_all=True, append_images=screens[1:], duration=[1400,1300,1300,2800], loop=0)
