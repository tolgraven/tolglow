"""Render annotated, progressive views of the two synthetic MIDI receipts."""
import re
from pathlib import Path
from PIL import Image, ImageDraw, ImageFont

root = Path(__file__).resolve().parent
sans = "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"
mono = "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf"
def font(path, size):
    return ImageFont.truetype(path, size)

def frames(name, title, rows):
    images = []
    for count in range(1, len(rows) + 1):
        im = Image.new("RGB", (920, 380), "#16201f")
        draw = ImageDraw.Draw(im)
        draw.text((30, 22), "TOLGLOW   /   VIRTUAL MIDI REPLAY", font=font(mono, 16), fill="#abc4bc")
        draw.text((30, 53), title, font=font(sans, 31), fill="#f0f5ed")
        draw.line((30, 111, 890, 111), fill="#48605a")
        for i, (label, value) in enumerate(rows[:count]):
            y = 139 + i * 50
            draw.text((30, y), label, font=font(sans, 20), fill="#a0b9b0")
            draw.text((300, y), value, font=font(mono, 19), fill="#eff2cc")
        images.append(im)
    images[-1].save(root / (name + ".png"))
    images[0].save(root / (name + ".gif"), save_all=True, append_images=images[1:],
                   duration=[1050] * (len(images)-1) + [2400], loop=0, disposal=1)

push = (root / "push.edn").read_text()
pad1, pad2 = re.findall(r':bytes "([^"]+)"', push)
assert ':note 37' in push and ':skipped []' in push
frames("push-input", "Learning two pad addresses", [
    ("During the first prompt", "32,768 active-sensing messages"),
    ("First pad learned", pad1),
    ("Between prompts", "92 33 6F  ·  ignored"),
    ("Second pad learned", pad2),
    ("Controls skipped", "0"),
])
xt = (root / "xtouch.edn").read_text()
messages = re.findall(r':message "([^"]+)"', xt)
for msg in ["Lost during color burst", "Lost during burst session close", "Selected MIDI port no longer exists"]:
    assert msg in messages
assert ':stage :alternation' in xt and ':stage :cleanup' in xt and ':closed-handles [1 2 3 4]' in xt
frames("xtouch-loss", "Keeping the receipt after an unplug", [
    ("Text stage", "Firmware answered"),
    ("Alternating colors", "Lost during color burst"),
    ("Closing the receiver", "Lost during burst session close"),
    ("Restoring the display", "Selected MIDI port no longer exists"),
    ("Session handles closed", "1, 2, 3, 4"),
])
