import re
from pathlib import Path

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.ticker import MultipleLocator

root = Path(__file__).parent
report = (root / 'outliers.txt').read_text()
render = re.search(r'Producer slot (\d+) — (\S+) ms to (\S+) ms .* (\S+) ms wall elapsed', report)
slot = int(render[1])
start, ready, elapsed = map(float, render.groups()[1:])
target = float(re.search(r'Target deadline (\S+) ms', report)[1])
miss = re.search(r'Missed producer wakes in measured target slots — slot (\d+) targeted (\S+) ms, woke at (\S+) ms', report)
miss_slot = int(miss[1])
miss_target, miss_release = map(float, miss.groups()[1:])
fast = report.split('Deliveries of this producer source —')[-1].splitlines()[0]
handoffs = [(int(slot), kind, int(frame), float(at)) for slot, kind, frame, at in
            re.findall(r'slot (\d+) (current|held) frame (\d+) at (\S+) ms', fast)]
assert len(handoffs) == 6 and all(item[2] == handoffs[0][2] for item in handoffs)

navy, ink, muted = '#182637', '#263a4d', '#4a6179'
light, paper = '#edf2f7', '#f7f9fc'
producer, current, missed = '#1f4faa', '#117a62', '#975300'
fig, ax = plt.subplots(figsize=(12, 6.5), dpi=140)
fig.patch.set_facecolor(paper)
fig.subplots_adjust(left=.195, right=.95, top=.74, bottom=.23)
fig.text(.065, .919, 'Slow producer render, held output', color=navy, size=25, weight='bold')
fig.text(.065, .86, 'Tolglow #387 · Synthetic input to the offline weighted-venue report', color=muted, size=12)
ax.set_facecolor(paper)
ax.set_xlim(39, 183)
ax.set_ylim(-.45, 2.52)
ax.set_yticks([0, 1, 2], ['Missed wake', 'Publisher handoff', 'Producer render'])
ax.tick_params(axis='both', length=0, labelcolor=ink, labelsize=10, pad=9)
ax.spines[['top', 'left', 'right']].set_visible(False)
ax.spines['bottom'].set_color('#9cb0c6')
ax.xaxis.set_major_locator(MultipleLocator(25))
ax.set_xlabel('Capture clock (ms)', color=muted, fontsize=11, labelpad=11)
ax.grid(axis='x', color='#dbe4ed', linewidth=1)
ax.set_axisbelow(True)
for y in [0, 1, 2]:
    ax.axhline(y, color=light, linewidth=8, zorder=1)
ax.vlines([target, target, target], [.88, 1.31, 2.26], [1.06, 2.06, 2.34],
          color=muted, linewidth=1.2, linestyles='dashed', zorder=2)
ax.plot([start, ready], [2, 2], linewidth=9, color=producer, solid_capstyle='round', zorder=3)
ax.text((start + ready)/2, 2.15, f'Slot {slot} · {elapsed:.0f} ms elapsed', color=producer,
        fontsize=11, ha='center', weight='bold')
ax.text(start, 1.75, f'{start:.0f} ms start', color=producer, fontsize=9, ha='center')
ax.text(ready, 1.75, f'{ready:.0f} ms ready', color=producer, fontsize=9, ha='center')
ax.text(target, 2.4, f'Target {target:.0f} ms', color=muted, fontsize=9, ha='center')
ax.plot([item[3] for item in handoffs], [1] * len(handoffs), color='#8da6ba', lw=1.5, zorder=2)
for publish_slot, kind, frame, at in handoffs:
    is_current = kind == 'current'
    ax.scatter(at, 1, marker='o' if is_current else 's', s=74,
               facecolor=current if is_current else paper, edgecolors=current,
               linewidths=1.7, zorder=3)
    ax.text(at, .77, f'Slot {publish_slot}', color=ink, fontsize=9, ha='center')
ax.text(112, 1.18, f'Frame {frame} · 1 current, 5 held', color=current, fontsize=11, ha='center', weight='bold')
ax.plot([miss_target, miss_release], [0, 0], color=missed, linewidth=1.6,
        linestyle=':', zorder=2)
ax.scatter(miss_target, 0, color=missed, marker='D', s=42, zorder=3)
ax.scatter(miss_release, 0, color=missed, marker='^', s=52, zorder=3)
ax.text(miss_target, .15, f'Slot {miss_slot} target {miss_target:.0f} ms', color=missed, fontsize=10, ha='center')
ax.text(miss_release, .15, f'Woke at {miss_release:.0f} ms', color=missed, fontsize=10, ha='center')
fig.text(.065, .110, f'Slot {slot} had no recorded delivery of its own producer source.', color=navy, size=12, weight='bold')
fig.text(.065, .063, 'Per-render GC overlap, stage wall times, and thread CPU are unknown in this input.', color=muted, size=11)
fig.savefig(root / 'outliers.png', facecolor=fig.get_facecolor())
