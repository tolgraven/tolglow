from pathlib import Path
from PIL import Image, ImageDraw, ImageFont

def render():
    captures = [
        ("capture-before-send.png", "1. Capture controls before sending"),
        ("capture-after-repl-send.png", "2. A REPL send updates the open panel and enables Open clip in Live"),
        ("capture-desktop.png", "3. Studio sends another phrase to the simulated Live Set"),
        ("capture-after-focus.png", "4. Open clip in Live selects the captured clip"),
    ]
    images = [Image.open(name).convert("RGB") for name, label in captures]
    width = min(1000, max(i.width for i in images))
    scale = min(1.0, width / max(i.width for i in images))
    size = (width, 44 + round(max(i.height for i in images) * scale))
    font = ImageFont.truetype("DejaVuSans.ttf", 16)
    frames = []
    for img, (_, label) in zip(images, captures):
        img.thumbnail((width, size[1]-44), Image.Resampling.LANCZOS)
        frame = Image.new("RGB", size, "#121613")
        frame.paste(img, (0, 44))
        ImageDraw.Draw(frame).text((12, 11), label, font=font, fill="#e9eae2")
        frames.append(frame)
    frames[0].save(Path("capture-live.gif"), save_all=True, append_images=frames[1:],
                   duration=[1700, 2200, 2000, 2000], loop=0)

if __name__ == "__main__":
    render()
