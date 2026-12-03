import csv
import io
import math
from pathlib import Path

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.ticker import MultipleLocator
from PIL import Image

root = Path(__file__).parent
with (root / 'witness.tsv').open() as source:
    longest, confirmed = list(csv.DictReader(source, delimiter='\t'))

navy, ink, muted = '#182637', '#263a4d', '#4a6179'
paper, soft = '#f7f9fc', '#eaf0f6'
producer, gc = '#1f4faa', '#117a62'


def render(focus=None):
    fig, ax = plt.subplots(figsize=(12, 6.35), dpi=140)
    fig.patch.set_facecolor(paper)
    fig.subplots_adjust(left=.245, right=.935, top=.735, bottom=.32)
    fig.text(.065, .91, 'GC overlap on the producer clock', color=navy, size=25, weight='bold')
    fig.text(.065, .85, '2,048 pixels · 64 movers · Linux · in-memory ArtDMX', color=muted, size=12)
    ax.set_facecolor(paper)
    ax.set_xlim(0, 163)
    ax.set_ylim(-.45, 1.64)
    ax.set_yticks([1, 0], [f'Longest render · slot {longest["slot"]}', f'Confirmed overlap · slot {confirmed["slot"]}'])
    ax.tick_params(axis='both', length=0, labelcolor=ink, labelsize=10, pad=10)
    ax.spines[['top', 'left', 'right']].set_visible(False)
    ax.spines['bottom'].set_color('#9cb0c6')
    ax.xaxis.set_major_locator(MultipleLocator(25))
    ax.grid(axis='x', color='#dbe4ed', linewidth=1)
    ax.set_axisbelow(True)
    ax.set_xlabel('Milliseconds since each render started', color=muted, fontsize=11, labelpad=10)

    for row, y in [(longest, 1), (confirmed, 0)]:
        start = float(row['start_ms'])
        duration = float(row['ready_ms']) - start
        lo = math.floor(float(row['overlap_lo_ms']) * 1000) / 1000
        hi = math.ceil(float(row['overlap_hi_ms']) * 1000) / 1000
        alpha = .34 if focus in [0, 1] and focus != y else 1
        ax.axhline(y, color=soft, linewidth=8, zorder=1)
        ax.plot([0, duration], [y, y], color=producer, linewidth=9, solid_capstyle='butt', alpha=alpha, zorder=2)
        ax.scatter([0, duration], [y, y], color=producer, marker='o', s=20, alpha=alpha, zorder=3)
        ax.text(duration, y+.13, f'{duration:.3f} ms ready', ha='right', color=producer, size=9, alpha=alpha)
        if row['pauses_ms'] != 'none':
            for interval in row['pauses_ms'].split(';'):
                left, right = [float(t)-start for t in interval.split(',')]
                ax.plot([left, right], [y, y], color=gc, linewidth=12, solid_capstyle='butt', alpha=alpha, zorder=4)
                ax.scatter([(left+right)/2], [y], color='white', marker='D', s=25, alpha=alpha, zorder=5)
            ax.text(72, y-.19, f'{lo:.3f}–{hi:.3f} ms recorded overlap', color=gc,
                    size=10, ha='left', weight='bold', alpha=alpha)
        else:
            ax.text(0, y-.23, 'No recorded GC pause overlap', color=ink, size=10, alpha=alpha)

    note = {
        None: '91 of 91 completed renders joined · 5 with confirmed overlap',
        1: 'The longest render had zero recorded GC pause overlap.',
        0: 'This render overlapped one recorded stop-the-world pause.',
        'summary': '91 of 91 completed renders joined · 5 with confirmed overlap',
    }[focus]
    fig.text(.065, .174, note, color=navy, size=14, weight='bold')
    fig.text(.065, .112, '240 complete ArtDMX deliveries · 18 JFR pauses across the full recording', color=muted, size=11)
    fig.text(.065, .069, 'Clock alignment bounds the overlap. This capture leaves per-render CPU and stage timings unknown.',
             color=muted, size=10)
    return fig

fig = render()
fig.savefig(root / 'gc-overlap.png', facecolor=fig.get_facecolor())
plt.close(fig)

frames = []
for focus in [1, 0, 'summary']:
    fig = render(focus)
    with io.BytesIO() as raw:
        fig.savefig(raw, format='png', facecolor=fig.get_facecolor())
        raw.seek(0)
        with Image.open(raw) as image:
            frames.append(image.convert('RGB').resize((1176, 622), Image.Resampling.LANCZOS))
    plt.close(fig)
frames[0].save(root / 'gc-overlap.gif', save_all=True, append_images=frames[1:],
               duration=[1250, 1500, 1650], loop=0, optimize=True, disposal=2)
