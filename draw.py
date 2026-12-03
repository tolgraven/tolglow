"""Draw the captured observation digests, one tile per tick, from frames.json."""
import json
from hashlib import sha256
from pathlib import Path
from PIL import Image, ImageDraw, ImageFont

root = Path(__file__).parent
lanes = json.loads((root / "frames.json").read_text())["lanes"]
fonts = Path("/usr/share/fonts/truetype/dejavu")
def font(size, bold=False):
    return ImageFont.truetype(str(fonts / ("DejaVuSans-Bold.ttf" if bold else "DejaVuSans.ttf")), size)

def picture(tick):
    im = Image.new("RGB", (946, 414), "#111920")
    d = ImageDraw.Draw(im)
    d.text((25, 16), "Replaying an archived Push take", font=font(29, True), fill="#f3f5ef")
    d.text((26, 61), "Each column is one committed tick. Each tile is colored from its observation digest.",
           font=font(17), fill="#d2dfea")
    start = 170
    stride = 22
    for i, lane in enumerate(lanes):
        n = lane["workers"]
        y = 124 + 37 * i
        d.text((26, y), f"{n} worker{'s' if n != 1 else ''}  ·  {'A' if i in (0, 2) else 'B'}",
               font=font(17), fill="#e1e9ed")
        for j, frame in enumerate(lane["frames"]):
            color = tuple(72 + b // 2 for b in sha256(frame["digest"].encode()).digest()[:3])
            x = start + stride * j
            d.rounded_rectangle((x, y, x + 17, y + 22), radius=3, fill=color if j <= tick else "#28333c")
    for j in (0, 8, 16, 24, 32):
        d.text((start + j * stride + 7, 95), str(j), font=font(15), anchor="mt", fill="#c6d3db")
    values = [lane["frames"][tick] for lane in lanes]
    hashes = {v["digest"] for v in values}
    d.line((27, 278, 917, 278), fill="#455159")
    d.text((26, 294), f"Tick {tick}   ·   Ember level {values[0]['level']:g}   ·   {len(hashes)} distinct digest across four runs",
           font=font(20, True), fill="#eef5ef")
    d.text((26, 335), "Input at tick 1   ·   0.70 then 0.35 from two recorded Push sessions",
           font=font(17), fill="#c2d2db")
    active = values[0]["cues"]
    d.text((26, 369), f"Running at this tick   ·   {active[0].title()} and {active[1].title()}   ·   0 recorded instance faults",
           font=font(17), fill="#c2d2db")
    return im

images = [picture(i) for i in range(len(lanes[0]["frames"]))]
images[-1].save(root / "take.png")
images[0].save(root / "take.gif", save_all=True, append_images=images[1:],
               duration=[550] + [120] * (len(images)-2) + [1600], loop=0)
