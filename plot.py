from io import BytesIO
from pathlib import Path
import re

import matplotlib.pyplot as plt
from PIL import Image

root = Path(__file__).parent
before = (root / "tol980-review-device-clock.log").read_text().splitlines()[0]
after = (root / "tol980-independent-recheck.log").read_text().splitlines()[0]


def value(line, key):
    return float(re.search(r":" + key + r" ([-\d.]+)", line).group(1))


def errors(line):
    onset = value(line.split(":onset {", 1)[1], "time-ms")
    return [abs(value(line, "feature-end-lag")), abs(onset - value(after, "expected-onset-time"))]


def panel(label, data, color):
    fig, ax = plt.subplots(figsize=(8, 3.55), dpi=140, facecolor="white")
    fig.subplots_adjust(left=0.19, right=0.94, top=0.68, bottom=0.24)
    fig.text(.05, .89, "Timing error after 30 seconds of device drift", fontsize=18, weight="bold")
    fig.text(.05, .78, label + "   ·   48 kHz capture, simulated device at −200 ppm", color="#46505b", fontsize=11)
    ax.barh([1, 0], data, color=color, height=.34)
    ax.set(yticks=[1, 0], yticklabels=["Feature hop", "Kick onset"], xlim=(0, 6.9), ylim=(-.6, 1.6),
           xticks=range(7), xlabel="Absolute timestamp error (ms)")
    ax.set_axisbelow(True)
    ax.grid(axis="x", color="#e4e7eb")
    ax.spines[["top", "right", "left"]].set_visible(False)
    ax.tick_params(length=0, pad=6)
    for y, error in zip([1, 0], data):
        ax.plot(error, y, marker="o", markersize=4, color=color)
        ax.text(error + .12, y, f"{error:.3f} ms", va="center", fontsize=10)
    stream = BytesIO()
    fig.savefig(stream, format="png")
    plt.close(fig)
    stream.seek(0)
    return Image.open(stream).convert("RGB")


old = panel("Earlier build", errors(before), "#a15b32")
new = panel("Corrected build", errors(after), "#197568")
new.save(root / "corrected.png")
old.save(root / "comparison.gif", save_all=True, append_images=[new], duration=[2800, 3500], loop=0)
