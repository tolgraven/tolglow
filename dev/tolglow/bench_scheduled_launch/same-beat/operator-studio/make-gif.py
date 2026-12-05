"""Turn Studio screenshots into a short GIF without modifying the interface."""
from pathlib import Path
from sys import argv

from PIL import Image

root = Path(argv[1])
if (root / "02-operator-limit-saved.png").exists():
    order = [
        ("01-operator-limit-edit", 1400),
        ("02-operator-limit-saved", 1700),
        ("00-agent-observation", 1200),
        ("03-configured-cap", 2200),
        ("04-scheduled-refusals", 2600),
    ]
else:
    order = [
        ("00-agent-observation", 1300),
        ("01-default-cap", 1600),
        ("02-operator-command", 2200),
        ("03-configured-cap", 2200),
        ("04-scheduled-refusals", 2600),
    ]

frames = []
for name, _duration in order:
    with Image.open(root / f"{name}.png") as screenshot:
        frames.append(screenshot.convert("RGB"))

frames[0].save(
    root / "studio-scheduled-launch-limit.gif",
    save_all=True,
    append_images=frames[1:],
    duration=[duration for _name, duration in order],
    loop=0,
    optimize=True,
)

with Image.open(root / "studio-scheduled-launch-limit.gif") as replay:
    assert replay.n_frames == len(order)
    assert replay.size == frames[0].size
