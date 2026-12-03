import json
from pathlib import Path
import sys

from PIL import Image, ImageDraw, ImageFont

captures = Path(sys.argv[1])
output = Path(sys.argv[2])
output.mkdir(parents=True, exist_ok=True)
devices = ["push-2", "push-3"]
variants = ["base", "fixed"]
labels = {"base": "Before", "fixed": "With the fix"}
steps = {
    "open-held": "Hold Shift and the cue pad",
    "touch-held": "Touch encoder 1 while the owner is still opening the stage",
    "open-admitted": "The show owner admits the stage with the encoder held",
    "turn-held": "Turn the already-held encoder one detent",
    "pad-released": "Lift the cue pad to launch",
}
colors = {"background": "#12171f", "text": "#f0f3f6",
          "muted": "#b3c2d0", "accent": "#9cd9df", "border": "#4c5a68"}
fonts = Path("/usr/share/fonts/truetype/dejavu")
header = ImageFont.truetype(str(fonts / "DejaVuSans-Bold.ttf"), 25)
label = ImageFont.truetype(str(fonts / "DejaVuSans.ttf"), 18)
notes = ImageFont.truetype(str(fonts / "DejaVuSansMono.ttf"), 15)


def description(frame):
    operations = [command["op"] for command in frame["commands"]]
    state = ", ".join(operations) if operations else "No show command"
    if frame["stage-level"] is not None:
        state += f"  |  Staged Level {frame['stage-level']}"
    if frame["instance-levels"]:
        state += f"  |  Running Level {frame['instance-levels'][0]}"
    return state


def render(step, observations):
    frame = Image.new("RGB", (1008, 536), colors["background"])
    draw = ImageDraw.Draw(frame)
    draw.text((24, 16), "Push 2  ·  Virtual MIDI and captured display", fill=colors["accent"], font=label)
    draw.text((24, 46), steps[step], fill=colors["text"], font=header)
    for variant, top in zip(variants, (94, 313)):
        draw.text((24, top - 7), labels[variant], fill=colors["muted"], font=label)
        with Image.open(captures / variant / f"push-2-{step}.png") as screenshot:
            frame.paste(screenshot.convert("RGB"), (24, top + 20))
        draw.rectangle((23, top + 19, 984, top + 180), outline=colors["border"])
        draw.text((24, top + 187), description(observations[variant]["push-2"][step]),
                  fill=colors["text"], font=notes)
    return frame


observations = {
    variant: {device["device"]: {frame["action"]: frame for frame in device["frames"]}
              for device in json.loads((captures / variant / "wire.json").read_text())["devices"]}
    for variant in variants
}
for device in devices:
    assert observations["base"][device]["turn-held"]["commands"] == []
    assert observations["base"][device]["pad-released"]["instance-levels"] == [0.25]
    assert [entry["op"] for entry in observations["fixed"][device]["turn-held"]["commands"]] == [
        "begin", "sample"]
    assert observations["fixed"][device]["pad-released"]["instance-levels"] == [0.375]
frames = [render(step, observations) for step in steps]
frames[3].save(output / "held-encoder-detent.png", optimize=True)
frames[0].save(output / "held-encoder-replay.gif", save_all=True, append_images=frames[1:],
               duration=[800, 1150, 1100, 1800, 1600], loop=0, disposal=2, optimize=True)
