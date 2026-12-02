"""Render ordered events observed on the early exact-frame run."""
from pathlib import Path
import re
import sys
from PIL import Image, ImageDraw, ImageFont

lines = [line for line in Path(sys.argv[1]).read_text().splitlines() if ":schedule :early-exact," in line]
frames = [int(re.search(r":frame (\d+)", line)[1]) for line in lines
          if ":event :packet-applied" in line and ":client :spectator" in line]
assert frames[-4:] == [5, 6, 7, 8]
events = ["kept-acknowledged", "original-predicate-timed-out", "still-blocked", "fresh-after-release"]
ordered = [next(i for i, line in enumerate(lines) if f":event :{event}" in line) for event in events]
assert ordered == sorted(ordered)
assert ":frame 5" in lines[ordered[0]]
assert ":sample-frames {8 10}" in lines[ordered[-1]]

def font(size, bold=False):
    return ImageFont.truetype(f"DejaVuSans{'-Bold' if bold else ''}.ttf", size)

def panel(index, current_frame, released, caption, detail):
    image = Image.new("RGB", (1040, 444), "#f6f7fa")
    draw = ImageDraw.Draw(image)
    ink, muted, rule = "#15223b", "#465675", "#d6deea"
    spectator, query = "#526786", "#08695d"
    draw.text((43, 26), "The ten-query update arrives before frame 8", fill=ink, font=font(31, True))
    draw.text((44, 71), "Java 21 replay over Jetty WebSockets", fill=muted, font=font(18))
    draw.rounded_rectangle((40, 119, 1000, 311), radius=13, fill="white", outline=rule, width=2)
    draw.text((67, 181), "Full-state spectator", fill=muted, font=font(18), anchor="lm")
    draw.text((67, 252), "Query-only reader", fill=muted, font=font(18), anchor="lm")
    frame_x = {5: 362, 6: 530, 7: 698, 8: 866}
    draw.line((frame_x[5], 182, frame_x[8], 182), fill=rule, width=3)
    for frame, x in frame_x.items():
        draw.text((x, 151), str(frame), fill=muted, font=font(17), anchor="mm")
        draw.ellipse((x - 6, 176, x + 6, 188), fill=spectator if frame <= current_frame else rule)
    draw.polygon(((362, 242), (372, 252), (362, 262), (352, 252)), fill=query)
    draw.text((378, 253), "Ten kept subscriptions ACKed", fill=query, font=font(17), anchor="lm")
    if released:
        draw.polygon(((866, 242), (876, 252), (866, 262), (856, 252)), fill=query)
        draw.text((847, 253), "Ten fresh values", fill=query, font=font(17, True), anchor="rm")
    elif current_frame == 8:
        draw.text((866, 254), "No matching packet", fill=muted, font=font(16), anchor="mm")
    draw.text((45, 332), caption, fill=ink, font=font(22, True))
    draw.text((45, 371), detail, fill=muted, font=font(17))
    for step in range(4):
        x = 45 + step * 31
        draw.rounded_rectangle((x, 414, x + 23, 420), radius=3, fill=query if step <= index else rule)
    return image

animation = [
    panel(0, 5, False, "Frame 5 · The query-only reader applies the kept set",
          "Seven queries are late and three are busy. All eight sampler threads are occupied."),
    panel(1, 7, False, "Frames 6–7 · The spectator keeps receiving frames",
          "The query-only reader still has the same ten subscription results."),
    panel(2, 8, False, "Frame 8 · The original predicate keeps waiting",
          "The spectator receives frame 8. The reader already ACKed the kept set at frame 5."),
    panel(3, 8, True, "Sampler release · The ten fresh values arrive",
          "Each kept subscription reports a fresh sample from frame 8."),
]
animation[0].save(sys.argv[2], save_all=True, append_images=animation[1:],
                  duration=[1300, 950, 1500, 2150], loop=0, optimize=True, disposal=2)
