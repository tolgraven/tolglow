from pathlib import Path
import re
import sys
import matplotlib.pyplot as plt

before = {
    "show": [(900, 111), (1000, 77), (1500, 77), (2000, 115), (2100, 119)],
    "ambient": [(900, 111), (1000, 51), (1500, 51), (2000, 115), (2100, 119)],
    "blackout": [(900, 111), (1000, 0), (1500, 0), (2000, 115), (2100, 119)],
}
log = Path(sys.argv[1]).read_text()
after = {
    mode: [(int(time), int(byte)) for time, byte in re.findall(r"\[(\d+) (\d+)\]", values)]
    for mode, values in re.findall(r"^\[:(show|ambient|blackout) (.*)\]$", log, re.M)
}
assert set(after) == set(before), after
assert after["ambient"] == before["ambient"]
assert after["blackout"] == before["blackout"]
assert after["show"] == [(900, 111), (1000, 115), (1500, 115), (2000, 115), (2100, 119)]

plt.rcParams.update({"font.size": 12, "axes.spines.top": False, "axes.spines.right": False})
fig, (default, replace) = plt.subplots(1, 2, figsize=(12, 4.7), sharex=True, sharey=True)
fig.patch.set_facecolor("#ffffff")
fig.suptitle("Captured dimmer output across transport stop and play", x=0.085, ha="left",
             fontsize=18, fontweight="bold", color="#112743")
for axis in (default, replace):
    axis.axvspan(1.0, 2.0, color="#eff2f8", zorder=0)
    axis.set_ylim(-4, 145)
    axis.set_yticks([0, 25, 50, 75, 100, 125])
    axis.set_xticks([1.0, 1.5, 2.0], ["1.0  Stop", "1.5", "2.0  Play"])
    axis.set_xlim(.83, 2.17)
    axis.set_xlabel("Host time (s)")
    axis.grid(axis="y", alpha=.3, zorder=0)
default.set_ylabel("Captured DMX byte")
default.set_title("Use the running cues", loc="left", fontweight="bold")
replace.set_title("Configured pause lighting", loc="left", fontweight="bold")

def trace(axis, samples, name, color, style):
    times, levels = zip(*samples)
    axis.plot([time / 1000 for time in times], levels, style, color=color, label=name,
              markersize=6, linewidth=2.2, drawstyle="steps-post")

trace(default, before["show"], "Before", "#ad431c", "--o")
trace(default, after["show"], "After", "#165b9d", "-o")
trace(replace, after["ambient"], "Ambient", "#5d2bac", "-o")
trace(replace, after["blackout"], "Blackout", "#304255", "--o")
default.annotate("Held at 115", (1.53, 115), xytext=(1.3, 129),
                 color="#165b9d", fontweight="bold")
default.annotate("Dropped to 77", (1.53, 77), xytext=(1.28, 57),
                 color="#ad431c", fontweight="bold")
for axis in (default, replace):
    axis.legend(loc="lower left", bbox_to_anchor=(0, -.43), ncols=2, frameon=False)
fig.subplots_adjust(left=.085, right=.98, top=.80, bottom=.28, wspace=.18)
fig.savefig(sys.argv[2], dpi=150, facecolor=fig.get_facecolor())
