#!/usr/bin/env python3
import csv
import json
from pathlib import Path

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.lines import Line2D
from PIL import Image

ROOT = Path(__file__).resolve().parent
BPM = 120
HANDOVER_MS = 500
FADE_BEATS = 8
FRAME_MS = 25
BACKGROUND = '#f4f7fb'
TEXT = '#132237'
SECONDARY = '#43546a'
GRID = '#dce4ef'
BASELINE = '#657185'
FIX = '#0068ab'


def load_capture(stem):
    with (ROOT / f'{stem}.csv').open(newline='') as csv_file:
        samples = list(csv.DictReader(csv_file))
    assert [int(row['time_ms']) for row in samples] == list(range(0, 4775, FRAME_MS))
    assert np.allclose([float(row['beat']) for row in samples],
                       [int(row['time_ms']) * BPM / 60_000 for row in samples])
    assert np.all(np.diff([int(row['owner_frame']) for row in samples]) == 1)
    packets = (ROOT / f'{stem}.artdmx').read_bytes()
    offset = 0
    for row in samples:
        header = packets[offset:offset + 18]
        assert header[:8] == b'Art-Net\x00'
        assert int.from_bytes(header[8:10], 'little') == 0x5000
        assert int.from_bytes(header[14:16], 'little') == 0
        length = int.from_bytes(header[16:18], 'big')
        assert 2 <= length <= 512
        assert int(row['dmx_u16']) == int.from_bytes(packets[offset + 18:offset + 20], 'big')
        offset += length + 18
    assert offset == len(packets)
    time = np.array([int(row['time_ms']) for row in samples])
    words = np.array([int(row['dmx_u16']) for row in samples])
    return (time - HANDOVER_MS) * BPM / 60_000, words


def handover_metrics(beats, words):
    start = int(np.flatnonzero(beats == 0.0)[0])
    end = int(np.flatnonzero(beats == FADE_BEATS)[0])
    peak = start + int(np.argmax(words[start:end + 1]))
    levels = words / 65535
    at = levels[start]
    before = (3 * at - 4 * levels[start - 1] + levels[start - 2]) / 2
    after = (-3 * at + 4 * levels[start + 1] - levels[start + 2]) / 2
    step = FRAME_MS * BPM / 60_000
    return {
        'handover_dmx_u16': int(words[start]),
        'peak_dmx_u16': int(words[peak]),
        'peak_percent': float(levels[peak] * 100),
        'peak_beat_after_handover': float(beats[peak]),
        'peak_ms_after_handover': round(float(beats[peak]) * 60_000 / BPM),
        'outgoing_level_per_beat': float(before / step),
        'incoming_level_per_beat': float(after / step),
        'velocity_jump_dmx8_per_frame': float(abs(after - before) * 255),
        'planned_end_dmx_u16': int(words[end]),
        'last_sample_before_end_dmx_u16': int(words[end - 1]),
    }


def figure():
    fig, axes = plt.subplots(1, 2, figsize=(10, 5.3), dpi=100,
                             gridspec_kw={'width_ratios': [1.28, 1]},
                             facecolor=BACKGROUND)
    fig.subplots_adjust(left=.087, right=.965, bottom=.17, top=.727, wspace=.23)
    fig.text(.087, .931, 'Dimmer ramp handover', fontsize=24, weight='bold', color=TEXT)
    fig.text(.087, .877, 'An 8-beat fade to black interrupts a 1-beat rise at its midpoint.',
             fontsize=13.2, color=SECONDARY)
    fig.legend(handles=[Line2D([0], [0], color=BASELINE, lw=2.4, linestyle='--',
                               label='Before · position only'),
                        Line2D([0], [0], color=FIX, lw=2.7,
                               label='After · position and velocity')],
               loc='upper left', bbox_to_anchor=(.08, .857), frameon=False, ncol=2,
               handlelength=2.1, columnspacing=1.6, fontsize=11,
               labelcolor=TEXT, borderpad=.15)
    for ax, title in zip(axes, ('Full fade', 'Handover close-up')):
        ax.set_title(title, fontsize=13, loc='left', color=TEXT, weight='bold', pad=12)
        ax.grid(axis='y', color=GRID, linewidth=.8)
        ax.set_axisbelow(True)
        for border in ('top', 'right'):
            ax.spines[border].set_visible(False)
        for border in ('left', 'bottom'):
            ax.spines[border].set_color('#aab7c8')
        ax.axvline(0, color='#99a9bd', linewidth=1.2, zorder=1)
        ax.tick_params(length=0, colors=SECONDARY, labelsize=10, pad=5)
        ax.set_xlabel('Beats from handover', fontsize=11, color=SECONDARY, labelpad=8)
    axes[0].set(xlim=(-.55, 8.18), ylim=(-2.5, 76), xticks=[0, 2, 4, 6, 8],
                yticks=[0, 15, 30, 45, 60, 75])
    axes[0].set_ylabel('Dimmer output (%)', fontsize=11, color=SECONDARY, labelpad=10)
    axes[1].set(xlim=(-.3, 1.2), ylim=(20, 72), xticks=[-.25, 0, .25, .5, .75, 1],
                yticks=[20, 30, 40, 50, 60, 70])
    axes[1].set_xticklabels(['−0.25', '0', '0.25', '0.5', '0.75', '1'])
    return fig, axes


def render_static(beats, baseline, fixed, fixed_metrics):
    fig, axes = figure()
    for ax in axes:
        ax.plot(beats, fixed, color=FIX, linewidth=2.75, zorder=3)
        ax.plot(beats, baseline, color=BASELINE, linewidth=2.2, linestyle='--', zorder=4)
    axes[0].annotate('Both reach black\nat beat +8', xy=(8, 0), xytext=(5.28, 27),
                     fontsize=10.4, color=TEXT,
                     arrowprops={'arrowstyle': '-', 'color': '#7d8ca0', 'shrinkB': 4})
    peak = (fixed_metrics['peak_beat_after_handover'], fixed_metrics['peak_percent'])
    axes[1].scatter(*peak, color=FIX, s=22, zorder=5)
    axes[1].annotate(f'{peak[1]:.1f}% at +{peak[0]:.2f} beat', xy=peak, xytext=(.43, 65.5),
                     fontsize=10.4, weight='bold', color=FIX,
                     arrowprops={'arrowstyle': '-', 'color': FIX, 'shrinkB': 4})
    axes[1].text(.03, 23.5, 'At beat 0 the fade takes over at 50%.',
                 fontsize=9.8, color=SECONDARY)
    fig.text(.087, .052, '16-bit ArtDmx captured from owner ticks every 25 ms at 120 BPM.',
             fontsize=10.5, color=SECONDARY)
    fig.savefig(ROOT / 'ramp-handover.png', dpi=140)
    plt.close(fig)


def render_gif(beats, baseline, fixed):
    fig, axes = figure()
    drawn = []
    for ax in axes:
        carried, = ax.plot([], [], color=FIX, linewidth=2.75, zorder=3)
        position, = ax.plot([], [], color=BASELINE, linewidth=2.2, linestyle='--', zorder=4)
        fixed_dot, = ax.plot([], [], 'o', color=FIX, ms=4.5, zorder=6)
        baseline_dot, = ax.plot([], [], 'o', color=BASELINE, ms=4, zorder=5)
        playhead = ax.axvline(beats[0], color='#bdc9d8', linewidth=1, zorder=2)
        drawn.append((position, carried, baseline_dot, fixed_dot, playhead))
    fig.text(.087, .045, 'Captured ArtDmx at 120 BPM · handover slowed',
             fontsize=10, color=SECONDARY)
    status = fig.text(.965, .045, '', ha='right', fontsize=10, color=TEXT)
    critical_region = np.flatnonzero((beats >= -.5) & (beats <= 1.05))
    remaining = np.flatnonzero((beats > 1.05) & (beats <= FADE_BEATS))
    frame_indexes = np.unique(np.r_[critical_region, remaining[::3], remaining[-1]])
    images, delays = [], []
    for n, index in enumerate(frame_indexes):
        span = slice(0, index + 1)
        for position, carried, baseline_dot, fixed_dot, playhead in drawn:
            position.set_data(beats[span], baseline[span])
            carried.set_data(beats[span], fixed[span])
            baseline_dot.set_data([beats[index]], [baseline[index]])
            fixed_dot.set_data([beats[index]], [fixed[index]])
            playhead.set_xdata([beats[index], beats[index]])
        status.set_text(f'Beat {beats[index]:+.2f}   ·   Before {baseline[index]:.1f}%   ·   After {fixed[index]:.1f}%')
        fig.canvas.draw()
        pixels = np.asarray(fig.canvas.buffer_rgba())
        rgb = Image.fromarray(pixels).convert('RGB')
        images.append(rgb.quantize(colors=96, dither=Image.Dither.NONE))
        delays.append(75 if beats[index] <= 1.05 else 60)
        if n == 0 or beats[index] in (0.0, .3, FADE_BEATS):
            delays[-1] += 350 if beats[index] != FADE_BEATS else 1000
    images[0].save(ROOT / 'ramp-handover.gif', save_all=True, append_images=images[1:],
                   duration=delays, loop=0, disposal=1, optimize=True)
    plt.close(fig)


def main():
    plt.rcParams.update({'font.family': 'DejaVu Sans', 'axes.unicode_minus': True})
    beats, baseline = load_capture('before')
    fixed_beats, fixed = load_capture('after')
    assert np.array_equal(beats, fixed_beats)
    assert np.array_equal(baseline[beats <= 0], fixed[beats <= 0])
    assert np.array_equal(baseline[beats >= 1], fixed[beats >= 1])
    assert np.all(baseline[beats >= FADE_BEATS] == 0)
    assert np.all(fixed[beats >= FADE_BEATS] == 0)
    metrics = {name: handover_metrics(beats, words)
               for name, words in [('before', baseline), ('after', fixed)]}
    assert metrics['before']['velocity_jump_dmx8_per_frame'] > 1
    assert metrics['after']['velocity_jump_dmx8_per_frame'] < 1
    (ROOT / 'metrics.json').write_text(json.dumps(metrics, indent=2) + '\n')
    render_static(beats, baseline * 100 / 65535, fixed * 100 / 65535, metrics['after'])
    render_gif(beats, baseline * 100 / 65535, fixed * 100 / 65535)


if __name__ == '__main__':
    main()
