"""Draw the captured DMX bytes. The sample times are explicit owner clocks."""

import csv
import sys
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont


def samples(path):
    with path.open(newline="") as handle:
        return [(float(time), int(committed), int(forecasted), digest)
                for time, committed, forecasted, digest in csv.reader(handle)]


def font(size, bold=False, mono=False):
    name = "DejaVuSansMono" if mono else "DejaVuSans"
    return ImageFont.truetype(f"{name}{'-Bold' if bold else ''}.ttf", size)


output, baseline_pin, candidate_pin, afterglow_pin = sys.argv[1:]
output = Path(output)
baseline = samples(output / "baseline.csv")
candidate = samples(output / "candidate.csv")
assert [(time, digest) for time, _, _, digest in baseline] == [
    (time, digest) for time, _, _, digest in candidate
]
assert len(baseline) == 3

background = "#111725"
panel = "#1c2639"
text = "#f6f7fb"
muted = "#b3c0d8"
grid = "#51637e"
owner = "#75b6ff"
raw = "#ffc687"
forecast = "#a9dcc9"

labels = ["Before either reload", "Last-good frame", "Deferred reload applies"]
series = [("Owner capture", owner), ("Baseline forecast", raw), ("Candidate forecast", forecast)]
captions = [
    f"Before either reload, the candidate preserves the sampled red byte ({baseline[0][1]}).",
    f"At fallback the candidate equals the owner's byte ({baseline[1][1]}).",
    f"After the deferred reload applies, both forecasts return {candidate[2][2]}.",
]


def chart(active):
    image = Image.new("RGB", (1240, 705), background)
    draw = ImageDraw.Draw(image)
    draw.text((50, 35), "Forecast during a reload fallback", font=font(44, bold=True), fill=text)
    draw.text((52, 102), "Three owner samples · DMX universe 1, channel 6 (red) · virtual capture", font=font(22), fill=muted)

    for index, (old, new) in enumerate(zip(baseline, candidate)):
        x = 50 + index * 388
        draw.rounded_rectangle((x, 167, x + 364, 528), radius=16, fill=panel,
                               outline=forecast if index == active else grid, width=2)
        draw.text((x + 21, 187), f"{old[0]:g} ms", font=font(20, mono=True), fill=muted)
        draw.text((x + 20, 220), labels[index], font=font(23, bold=True), fill=text)
        values = (old[1], old[2], new[2])
        for row, ((label, color), value) in enumerate(zip(series, values)):
            y = 282 + row * 74
            draw.text((x + 20, y), label, font=font(18), fill=muted)
            draw.text((x + 341, y - 3), str(value), font=font(22, bold=True, mono=True), fill=text, anchor="ra")
            draw.rounded_rectangle((x + 21, y + 31, x + 343, y + 42), radius=4, fill=background)
            span = round(322 * value / 255)
            if span:
                draw.rounded_rectangle((x + 21, y + 31, x + 21 + span, y + 42), radius=4, fill=color)

    draw.text((52, 558), captions[active], font=font(25, bold=True), fill=text)
    draw.text((52, 599), "Bar length shows a byte on a 0–255 scale. Sample labels are show-clock inputs.", font=font(19), fill=muted)
    draw.text((52, 650), f"Tolglow baseline {baseline_pin[:12]}  ·  candidate {candidate_pin[:12]}  ·  Afterglow {afterglow_pin[:12]}",
              font=font(18, mono=True), fill=muted)
    return image


chart(1).save(output / "forecast-fallback.png", optimize=True)
frames = [chart(stage).quantize(colors=128) for stage in range(len(labels))]
frames[0].save(output / "forecast-fallback.gif", save_all=True, append_images=frames[1:],
               duration=[1250, 2050, 1500], loop=0, optimize=True)
