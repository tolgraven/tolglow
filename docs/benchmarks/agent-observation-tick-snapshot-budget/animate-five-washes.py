"""Render a GIF from the five-wash wire trace and pinned-tokenizer report."""
import argparse
import gzip
from functools import lru_cache
from hashlib import sha256
import json
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

W, H = 900, 610
PAPER = '#f4f8fa'
INK = '#15293b'
MUTED = '#496176'
LINE = '#cddce3'
BLUE = '#edf4f9'
TEAL = '#146660'
MINT = '#e5f3ee'
RUST = '#963b28'
PEACH = '#f8eee8'


@lru_cache

def font(size, face='regular'):
    families = {'regular': 'DejaVuSans.ttf', 'bold': 'DejaVuSans-Bold.ttf', 'code': 'DejaVuSansMono.ttf'}
    return ImageFont.truetype(families[face], size)


def put(draw, x, y, text, size, face='regular', color=INK, anchor='la'):
    draw.text((x, y), str(text), font=font(size, face), fill=color, anchor=anchor)


def card(draw, box, color='white'):
    draw.rounded_rectangle(box, radius=14, fill=color, outline=LINE, width=1)


def frame(title, caption, active_step, beat_frame, run_total, holds_total):
    image = Image.new('RGB', (W, H), PAPER)
    draw = ImageDraw.Draw(image)
    put(draw, 40, 23, 'MEASURED TICK REPLAY', 16, 'bold', TEAL)
    scenario = f'Frame {beat_frame}  /  {run_total} washes  /  {holds_total} performer holds'
    put(draw, W - 40, 24, scenario, 15, 'regular', MUTED, 'ra')
    put(draw, 40, 53, title, 32, 'bold')
    put(draw, 40, 103, caption, 20, 'regular', MUTED)
    draw.line((40, 547, W - 40, 547), fill=LINE)
    for x, step in zip((40, 232, 428, 630), ('Before', 'Candidate', 'Read run page', 'Read holds page')):
        if step == active_step:
            draw.rounded_rectangle((x - 7, 566, x + 175, 597), radius=8, fill=MINT)
        put(draw, x + 4, 571, step, 16, 'bold' if step == active_step else 'regular',
            TEAL if step == active_step else MUTED)
    return image, draw


def basis_card(draw, snapshot):
    card(draw, (504, 152, 860, 455), MINT)
    put(draw, 526, 170, 'Snapshot basis preserved', 22, 'bold', TEAL)
    fields = [('FRAME', snapshot['id']['frame']), ('TOKEN', snapshot['token']), ('DIGEST', snapshot['digest'])]
    for y, (label, value) in zip((220, 290, 360), fields):
        put(draw, 526, y, label, 14, 'bold', MUTED)
        put(draw, 526, y + 22, value, 20, 'code')
    put(draw, 526, 423, 'Snapshot and page match', 16, 'bold', TEAL)


def row(draw, y, row_id, row_value, emphasized=False, deferred=False):
    color = MUTED if deferred else INK
    if emphasized or deferred:
        draw.rounded_rectangle((59, y, 497, y + 39), radius=7, fill=PEACH if emphasized else BLUE)
    put(draw, 72, y + 8, row_id, 21, 'code', color)
    put(draw, 184, y + 10, row_value[0], 18, 'regular', color)
    label = 'On next page' if deferred else row_value[3]
    put(draw, 479, y + 10, label, 17, 'bold' if deferred else 'regular', color, 'ra')


def snapshot_frame(snapshot, hidden_rows, counts, cap, is_candidate, scenario):
    inline = snapshot['run']['rows']
    total = snapshot['run'].get('total', len(inline))
    stage = 'Candidate' if is_candidate else 'Before'
    title = 'Tick snapshot pages running instances' if is_candidate else 'Five washes exceed the tick target'
    caption = f'{len(inline)} of {total} running-instance rows inline'
    if hidden_rows:
        caption += f'  ·  run.more = {str(snapshot["run"]["more"]).lower()}'
    image, draw = frame(title, caption, stage, *scenario)
    card(draw, (40, 152, 517, 521))
    put(draw, 61, 169, 'Running instances', 23, 'bold')
    put(draw, 72, 210, 'INSTANCE', 14, 'bold', MUTED)
    put(draw, 184, 210, 'CUE', 14, 'bold', MUTED)
    put(draw, 479, 210, 'STATE', 14, 'bold', MUTED, 'ra')
    for i, (row_id, value) in enumerate({**inline, **hidden_rows}.items()):
        row(draw, 239 + i * 48, row_id, value, emphasized=not is_candidate and i == total - 1,
            deferred=row_id in hidden_rows)
    card(draw, (537, 152, 860, 521), MINT if is_candidate else PEACH)
    accent = TEAL if is_candidate else RUST
    measured = counts["tokens"]
    put(draw, 560, 174, 'Exact snapshot tokens', 19, 'bold', accent)
    put(draw, 558, 201, measured, 79, 'bold', accent)
    put(draw, 560, 305, f'{cap}-token target', 25, 'bold')
    delta = measured - cap
    relation = f'{abs(delta)} tokens {"above" if delta > 0 else "below"} target' if delta else "At the target"
    put(draw, 560, 351, relation, 19)
    if is_candidate:
        put(draw, 560, 393, f'Paging estimate   {counts["weighted_estimate"]}', 17, 'bold', TEAL)
    put(draw, 560, 442, 'Both pinned Qwen2.5-Coder', 16, 'regular', MUTED)
    put(draw, 560, 468, 'tokenizers measured this count', 16, 'regular', MUTED)
    return image


def run_frame(snapshot, page, measured, scenario):
    image, draw = frame('The next page returns the remaining washes',
                        'Use the same session and pass the snapshot token as base.', 'Read run page', *scenario)
    card(draw, (40, 152, 484, 455))
    put(draw, 61, 170, 'Page request', 22, 'bold')
    for y, (label, value) in zip((220, 268, 316, 364), [
        ('path', json.dumps(page['path'], separators=(',', ':'))),
        ('offset', page['offset']), ('profile', snapshot['profile']), ('base', snapshot['token'])
    ]):
        put(draw, 61, y, label, 19, 'regular', MUTED)
        put(draw, 164, y, value, 20, 'code')
    level_col = page['legend'].index('params')
    row_id, row_data = list(page['rows'].items())[-1]
    text = f'{row_id}  /  {row_data[0]}  /  {row_data[3]}  /  level {row_data[level_col]["level"]}'
    card(draw, (40, 465, 860, 532), BLUE)
    returned = '   '.join(page['rows'])
    put(draw, 59, 473, f'Returned   {returned}', 18, 'code')
    put(draw, 59, 500, f'Fifth wash   {text}', 17, 'code')
    put(draw, 838, 473, f'{measured} tokens in page', 17, 'bold', TEAL, 'ra')
    basis_card(draw, snapshot)
    return image


def holds_frame(snapshot, page, scenario):
    image, draw = frame('All five performer holds are still readable',
                        'Read humans.holds with the same observation basis.', 'Read holds page', *scenario)
    card(draw, (40, 152, 484, 455))
    put(draw, 60, 170, f'humans.holds  /  offset {page["offset"]}', 20, 'code')
    put(draw, 60, 211, 'DESTINATION', 14, 'bold', MUTED)
    put(draw, 459, 211, 'GRACE END', 14, 'bold', MUTED, 'ra')
    for i, held in enumerate(page['rows']):
        y = 238 + 40 * i
        if i == len(page['rows']) - 1:
            draw.rounded_rectangle((55, y - 3, 468, y + 29), radius=7, fill=MINT)
        put(draw, 60, y, held['dest'], 19, 'code')
        put(draw, 459, y, f'beat {held["until_beat"]}', 19, 'regular', TEAL, 'ra')
    basis_card(draw, snapshot)
    card(draw, (40, 469, 860, 522), BLUE)
    inline = len(snapshot['humans']['holds'])
    put(draw, 59, 486, f'{inline} inline holds  /  {len(page["rows"])} rows returned in the holds page', 18, 'bold')
    return image


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('trace', type=Path)
    parser.add_argument('report', type=Path)
    parser.add_argument('output', type=Path)
    args = parser.parse_args()
    trace_bytes = args.trace.read_bytes()
    if args.trace.suffix == ".gz":
        trace_bytes = gzip.decompress(trace_bytes)
    trace = json.loads(trace_bytes)
    report = json.loads(args.report.read_bytes())
    assert sha256(trace_bytes).hexdigest() == report['trace_sha256']
    samples = report['pilots']['phone-pilot']['samples']
    assert samples == report['pilots']['mac-pilot']['samples']

    prefix = 'sweep-05-'
    names = [prefix + suffix for suffix in ('before-tick', 'after-tick', 'run-continuation', 'hold-continuation')]
    before, after, run, holds = (json.loads(trace[key]['wire']) for key in names)
    cap = trace[names[1]]['cap']
    previous_tokens, candidate_tokens, page_tokens = (samples[key]['tokens'] for key in names[:3])
    assert previous_tokens > cap >= candidate_tokens
    assert before['id'] == after['id'] == run['id'] == holds['id']
    for field in ('token', 'digest'):
        assert after[field] == run[field] == holds[field]
    assert before['run']['rows'] == {**after['run']['rows'], **run['rows']}
    assert run['offset'] == len(after['run']['rows'])
    assert len(holds['rows']) == after['humans']['holds_total'] == run['total'] == 5
    scenario = after['id']['frame'], run['total'], holds['total']
    images = [snapshot_frame(before, {}, samples[names[0]], cap, False, scenario),
              snapshot_frame(after, run['rows'], samples[names[1]], cap, True, scenario),
              run_frame(after, run, page_tokens, scenario), holds_frame(after, holds, scenario)]
    images[0].save(args.output, save_all=True, append_images=images[1:], loop=0,
                   duration=[3800, 4000, 5600, 4700], optimize=True, disposal=2)


if __name__ == '__main__':
    main()
