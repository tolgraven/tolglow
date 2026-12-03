"""Render the counts from clojure.test for the newly registered namespaces."""
import json
from pathlib import Path
from PIL import Image, ImageDraw, ImageFont

folder = Path(__file__).parent
report = json.loads((folder / "receipt.json").read_text())
suites = report["results"][:-2]
assert len(suites) == 11 and all(s["error"] == s["fail"] == 0 for s in suites)
fonts = Path("/usr/share/fonts/truetype/dejavu")
def font(n, bold=False):
    return ImageFont.truetype(str(fonts / ("DejaVuSans-Bold.ttf" if bold else "DejaVuSans.ttf")), n)

groups = [
    ("Studio authoring", ["Card layouts", "Parameter controls", "Slot grids"]),
    ("Music and native services", ["Ableton Live devices", "Section tempo", "Native resource lookup", "Studio access", "Browser origins"]),
    ("Video and visualization", ["Video editing", "Control geometry", "Shared parameter frames"]),
]

def frame(active):
    image = Image.new("RGB", (850, 495), "#141c21")
    draw = ImageDraw.Draw(image)
    draw.text((34, 20), f"{sum(s['test'] for s in suites)} tests now run in both named suites", font=font(27, True), fill="#e9f2f2")
    draw.text((35, 67), "Passed on the JVM  ·  counts from the focused run", font=font(17), fill="#afbec7")
    n = 0
    y = 110
    for i, (name, labels) in enumerate(groups):
        color = "#96e1d0" if active in (i,3) else "#b1bfcb"
        draw.text((35, y), name, font=font(17, True), fill=color)
        for label in labels:
            s = suites[n]
            draw.text((335, y), label, font=font(17), fill="#d3dfe4")
            draw.text((790, y), str(s["test"]), anchor="ra", font=font(17, True), fill=color)
            y += 26
            n += 1
        draw.line((35,y+7,804,y+7),fill="#35424a")
        y += 30
    return image

frames = [frame(i) for i in range(4)]
frames[-1].save(folder / "jvm-lanes.png")
frames[0].save(folder / "jvm-lanes.gif", save_all=True, append_images=frames[1:], duration=1700, loop=0)
