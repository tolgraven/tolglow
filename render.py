"""Build the beat-5 still and replay from the paired capture files."""

from dataclasses import dataclass
from pathlib import Path
import argparse
import re

from PIL import Image, ImageDraw, ImageFont, PngImagePlugin


@dataclass(frozen=True)
class Sample:
    time: int
    beat: str
    cue_status: str
    cue_byte: int
    set_byte: int


TICKS = (2475, 2500, 2525)
TARGET = TICKS[1]
REGULAR_SAMPLE = re.compile(
    r"^\{:ms (\d+), :beat ([^,]+), :cue-5 \{[^}]*?:status :(pending|fired)"
    r".* :dmx \[(\d+) \d+ (\d+) \d+\]\}$"
)


def capture_samples(path):
    data = path.read_text().splitlines()
    start = data.index(":regular") + 1
    end = data.index(":sparse", start)
    rows = {}
    for sample in data[start:end]:
        fields = REGULAR_SAMPLE.fullmatch(sample)
        if fields is None:
            raise ValueError(f"Unrecognized regular-clock sample in {path}: {sample}")
        time, beat, status, cue_byte, set_byte = fields.groups()
        rows[int(time)] = Sample(int(time), beat, status, int(cue_byte), int(set_byte))
    return [rows[time] for time in TICKS]


def runtime_pin(path):
    pin = path.read_text().splitlines()[0].split()
    if len(pin) != 2 or pin[0] != "Tolglow" or not re.fullmatch("[a-f0-9]{40}", pin[1]):
        raise ValueError(f"Missing full Tolglow source pin in {path}")
    return pin[1]


def first_fired(samples):
    return next(sample for sample in samples if sample.cue_status == "fired")


FONT_ROOT = Path("/usr/share/fonts/truetype")
FONTS = {
    "regular": FONT_ROOT / "noto/NotoSans-Regular.ttf",
    "bold": FONT_ROOT / "noto/NotoSans-Bold.ttf",
    "mono": FONT_ROOT / "dejavu/DejaVuSansMono.ttf",
}
WIDTH = 864
HEIGHT = 904
MARGIN = 42
SLOTS = [(42, 290), (308, 556), (574, 822)]
INK = "#182733"
MUTED = "#445766"
ACCENT = "#075451"
AMBER = "#814417"
AMBER_FILL = "#fff4e7"
GREEN_FILL = "#e8f7f1"
CELL = "#f1f5f6"
RULE = "#d8e0e2"


def plot(baseline, candidate, before_pin, after_pin, focus=None):
    frame = Image.new("RGB", (WIDTH, HEIGHT), "#ffffff")
    draw = ImageDraw.Draw(frame)

    def label(x, y, value, *, size=26, style="regular", fill=INK, anchor="lt"):
        font = ImageFont.truetype(FONTS[style], size)
        draw.text((x, y), value, fill=fill, font=font, anchor=anchor)

    def rail(y, title, samples, accent):
        trigger = first_fired(samples)
        offset = trigger.time - TARGET
        timing = f"{offset} ms late" if offset > 0 else "On target"
        label(MARGIN, y, title, size=35, style="bold")
        label(WIDTH - MARGIN, y + 6, timing, size=25, style="bold", fill=accent, anchor="rt")
        label(MARGIN, y + 50, "Owner beat at target", size=24, fill=MUTED)
        label(MARGIN + 266, y + 50, samples[1].beat, size=24, style="mono", fill=accent)

        for index, (bounds, sample) in enumerate(zip(SLOTS, samples)):
            left, right = bounds
            middle = (left + right) // 2
            top = y + 89
            fired = sample.cue_status == "fired"
            fill = GREEN_FILL if fired else CELL
            if sample.time == TARGET and not fired:
                fill = AMBER_FILL
            draw.rounded_rectangle((left, top, right, top + 108), radius=15, fill=fill)
            label(middle, top + 15, f"{sample.cue_byte} / {sample.set_byte}", size=36, style="bold", anchor="mt")
            status_color = ACCENT if fired else MUTED
            if sample.time == TARGET and not fired:
                status_color = AMBER
            status = {
                "pending": "Cue pending",
                "fired": "Fires this tick" if sample.time == trigger.time else "Already fired",
            }[sample.cue_status]
            label(middle, top + 69, status, size=24, fill=status_color, anchor="mt")
            if focus == index:
                draw.rounded_rectangle((left, top, right, top + 108), radius=15, outline=ACCENT, width=4)

    label(MARGIN, 38, "Tolglow  /  #1191", size=25, style="bold", fill=ACCENT)
    label(MARGIN, 80, "The cue lands on beat 5", size=53, style="bold")
    label(MARGIN, 154, "120 BPM  ·  render ticks every 25 ms", size=28, fill=MUTED)
    label(MARGIN, 199, "DMX bytes for the cue / scheduled set", size=24, fill=MUTED)

    tick_labels = ("PRIOR TICK", "TARGET TICK", "NEXT TICK")
    for index, ((left, right), heading, tick) in enumerate(zip(SLOTS, tick_labels, TICKS)):
        middle = (left + right) // 2
        is_target = tick == TARGET
        is_focused = index == focus
        fill = "#dbeeea" if is_target or is_focused else CELL
        draw.rounded_rectangle((left, 243, right, 316), radius=14, fill=fill)
        if is_focused:
            draw.rounded_rectangle((left, 243, right, 316), radius=14, outline=ACCENT, width=4)
        label(middle, 255, heading, size=20, style="bold", fill=ACCENT if is_target else MUTED, anchor="mt")
        label(middle, 283, f"{tick:,} ms", size=26, style="bold", anchor="mt")

    rail(339, "Baseline", baseline, AMBER)
    separator_y = 552
    draw.line((MARGIN, separator_y, WIDTH - MARGIN, separator_y), fill=RULE, width=2)
    rail(571, "Corrected", candidate, ACCENT)

    draw.line((MARGIN, 797, WIDTH - MARGIN, 797), fill=RULE, width=2)
    label(MARGIN, 816, "ArtDmx universe 1 · channels 1 / 3 · capture sink", size=23, fill=MUTED)
    label(MARGIN, 850, "Hardware timing unmeasured", size=23, fill=MUTED)
    if focus is None:
        label(WIDTH - MARGIN, 852, f"{before_pin[:8]} → {after_pin[:8]}", size=20, style="mono", fill=MUTED, anchor="rt")
    else:
        label(WIDTH - MARGIN, 850, "Slow-motion replay", size=23, fill=MUTED, anchor="rt")
    return frame


def render(root):
    baseline = capture_samples(root / "baseline/results.edn")
    candidate = capture_samples(root / "candidate/results.edn")
    before_pin = runtime_pin(root / "baseline/sources.txt")
    after_pin = runtime_pin(root / "candidate/sources.txt")
    if first_fired(baseline).time != TICKS[2] or first_fired(candidate).time != TARGET:
        raise ValueError("The captures do not support the figure's timing comparison")
    if candidate[0].cue_status != "pending":
        raise ValueError("The corrected cue fired before the target")

    description = (
        "Three Tolglow render ticks around beat 5, captured in an in-process ArtDmx sink. "
        f"At 2,500 ms, baseline owner beat {baseline[1].beat} left the cue pending and "
        f"channels 1 and 3 at {baseline[1].cue_byte} and {baseline[1].set_byte}. "
        f"The corrected owner beat was {candidate[1].beat}, the cue fired, and those channels "
        f"were {candidate[1].cue_byte} and {candidate[1].set_byte}. "
        "The baseline cue fired at the 2,525 ms tick. Hardware timing was unmeasured."
    )
    args = (baseline, candidate, before_pin, after_pin)
    png_meta = PngImagePlugin.PngInfo()
    png_meta.add_text("Description", description)
    png_meta.add_text("Sources", f"Tolglow baseline {before_pin}. Tolglow candidate {after_pin}.")
    plot(*args).save(root / "beat-5-capture.png", pnginfo=png_meta, optimize=True)

    frames = [plot(*args, focus=index) for index in range(len(TICKS))]
    palette = frames[1].quantize(colors=160, method=Image.Quantize.MEDIANCUT)
    frames = [frame.quantize(palette=palette, dither=Image.Dither.NONE) for frame in frames]
    frames[0].save(
        root / "beat-5-replay.gif",
        save_all=True,
        append_images=frames[1:],
        duration=[850, 2250, 1500],
        loop=0,
        optimize=True,
        comment=description.encode(),
    )
    (root / "alt-text.txt").write_text(description + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", nargs="?", type=Path, default=Path(__file__).resolve().parent)
    render(parser.parse_args().root)
