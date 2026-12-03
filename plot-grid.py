import json
from pathlib import Path
import sys

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt

source, destination = map(Path, sys.argv[1:])
report = json.loads(source.read_text())
takes = report['normal-takes']
max_light = max(light for take in takes for _, light, _ in take['frames'])
max_error = max(error for take in takes for error in take['error-beats'])
ink = '#172d34'
quiet = '#586970'
canvas = '#f6f7f2'
colors = ['#197f75', '#285b9d', '#a0502d']
plt.rcParams.update({'font.family': 'DejaVu Sans', 'font.size': 11, 'text.color': ink,
                     'axes.labelcolor': ink, 'axes.edgecolor': '#a5b0aa', 'xtick.color': quiet,
                     'ytick.color': quiet, 'figure.facecolor': canvas, 'axes.facecolor': canvas})

fig = plt.figure(figsize=(10.5, 6), dpi=150)
ax, detail = fig.subplots(2, 1, gridspec_kw={'height_ratios': [2.15, 1]})
fig.subplots_adjust(left=.18, right=.95, top=.79, bottom=.16, hspace=.61)
fig.text(.08, .93, 'One recorded kick, three tempos', fontsize=24, fontweight='bold')
fig.text(.08, .875, 'Captured dimmer packets line up on the same musical beats.', fontsize=12, color=quiet)

for i, (take, color) in enumerate(zip(takes, colors)):
    base = 2 - i
    beats, levels, _ = zip(*take['frames'])
    scaled = [base + .7 * light / max_light for light in levels]
    ax.fill_between(beats, base, scaled, color=color, alpha=.19, step='post')
    ax.step(beats, scaled, color=color, lw=2, where='post')
    ax.hlines(base, 0, 4, color='#a5b0aa', linewidth=.6)
for onset in (note[0] for note in report['source-notes'] if note[1] > 0):
    ax.axvline(onset, color='#8a9693', lw=.85, ls=(0, (3, 5)), zorder=0)
ax.set(xlim=(0, 4), ylim=(-.12, 2.95), xticks=[0, 1, 2, 3, 4], xlabel='Transport beat',
       yticks=[2.33, 1.33, .33], yticklabels=[f'{entry["bpm"]:g} BPM' for entry in takes])
ax.tick_params(axis='y', length=0)
ax.set_title('Captured dimmer level by tempo', loc='left', fontsize=12, fontweight='bold', pad=10)

start = next(note[0] for note in report['source-notes'] if note[1] > 0)
groove = takes[0]['onsets'][0]
straight = report['no-groove'][0]
for (beat, row, name, color) in [(start, 2, 'Recorded', quiet), (groove, 1, 'Offset applied', colors[0]),
                                 (straight, 0, 'Offset disabled', colors[2])]:
    detail.hlines(row, .61, .69, color='#c9d0cc', lw=1)
    detail.scatter([beat], [row], s=52, color=color, zorder=3)
    detail.text(beat+.0015, row+.035, f'{beat:.5f}', va='bottom', color=color, fontsize=9)
detail.set(xlim=(.61, .69), ylim=(-.28, 2.47), xticks=[.62, .64, .66, .68], xlabel='Transport beat',
           yticks=[2, 1, 0], yticklabels=['Recorded', 'Offset applied', 'Offset disabled'])
detail.tick_params(axis='y', length=0)
detail.set_title('First swung attack', loc='left', fontsize=12, fontweight='bold', pad=10)

for axis in [ax, detail]:
    for edge in ['left', 'top', 'right']:
        axis.spines[edge].set_visible(False)
fig.text(.08, .04, f'Grid 1/{report["grid"]["division"]} note   ·   Maximum snap {report["grid"]["max-error-beats"]:.5f} beat'
                   f'   ·   Maximum applied error {max_error:.5f} beat', color=quiet, fontsize=10)
fig.savefig(destination, facecolor=canvas)
