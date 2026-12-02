#!/usr/bin/env python3
"""Render illustrated checkpoints from the recorded socket trace."""

import argparse
import re
from collections import Counter
from functools import lru_cache
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont, PngImagePlugin


ROOT = Path(__file__).resolve().parent
BACKGROUND = '#121a20'
ROW_A = '#1c2730'
ROW_B = '#18232b'
PENDING = '#151e25'
LINE = '#354653'
TEXT = '#f1f3f2'
MUTED = '#b7c5cf'
AMBER = '#ffd098'
MINT = '#a4e1c4'
COLS = (40, 258, 612)
COL_ENDS = (248, 598, 958)
SIZE = (1000, 489)
DESCRIPTION = ('Diagram of a controlled WebSocket trace for the scoped shutdown test. '
               'Both tests received a late unavailable result. The original failed the first assertion. '
               'The revised test acknowledged the stale frame and received a fresh broken-scope patch. '
               'Both tests confirmed the healthy value, two 1001 closes, zero clients and one release per scope.')


@lru_cache(maxsize=None)
def font(size, style='regular'):
    suffix = {'regular': 'Sans', 'bold': 'Sans-Bold', 'mono': 'SansMono'}[style]
    return ImageFont.truetype(f'DejaVu{suffix}.ttf', size)


def projection(item):
    return f'{item["kind"]} · {item["result"]}', 'mono', TEXT


def counters(run):
    return (f'{run["passed"]} passed · {run["failed"]} failed · {run["errors"]} errors',
            'bold', AMBER if run['failed'] or run['errors'] else MINT)


def teardown_cells(run):
    broken = run['releases']['broken']
    healthy = run['releases']['healthy']
    return (
        ((f'Broken {broken[0]} ({broken[1]}) · Healthy {healthy[0]} ({healthy[1]})', 'bold', TEXT),),
        ((f'Sockets closed with {run["codes"][0]} and {run["codes"][1]}', 'bold', TEXT),
         (f'{run["clients"]} clients remained', 'regular', MUTED)),
    )


def make_rows(trace):
    before = trace['before']
    after = trace['after']

    def stale_cell(run):
        stale = run['first']
        return ((f'{stale["kind"]} · {{:error {stale["error"]}}}', 'mono', AMBER),
                (f':stale {{:reason {stale["reason"]}}}', 'mono', MUTED))

    before_release, before_close = teardown_cells(before)
    after_release, after_close = teardown_cells(after)
    return [
        ('Broken scope', 'First query frame', stale_cell(before), stale_cell(after)),
        ('Broken scope', 'Fresh projection',
         (('First result assertion failed', 'bold', AMBER), ('Test moved on to the healthy scope', 'regular', MUTED)),
         (projection(after['fresh']['broken']), ('Received after acknowledging the stale frame', 'regular', MUTED))),
        ('Healthy scope', 'Fresh projection',
         (projection(before['fresh']['healthy']),), (projection(after['fresh']['healthy']),)),
        ('Scope cleanup', 'Release callbacks', before_release, after_release),
        ('Socket shutdown', 'Close codes and client map', before_close, after_close),
        ('Focused test', 'Assertions', (counters(before),), (counters(after),)),
    ]


def field(line, name, pattern):
    match = re.search(fr':{name} ({pattern})', line)
    if match is None:
        raise ValueError(f'Missing :{name} in {line}')
    return match[1]


def run_observations(events, revision):
    lines = [line for line in events if field(line, 'revision', r':[a-z]+') == f':{revision}']
    by_event = {}
    for line in lines:
        by_event.setdefault(field(line, 'event', r':[a-z]+'), []).append(line)

    frame_lines = by_event[':frame']
    broken_frames = [line for line in frame_lines if ':scope :broken' in line]
    stale = next(line for line in broken_frames if ':stale' in line)
    first = {'kind': field(stale, 'kind', r':[a-z]+'),
             'error': field(stale, 'error', r':[a-z]+'),
             'reason': field(stale, 'reason', r':[a-z]+')}
    fresh = {
        field(line, 'scope', r':[a-z]+').lstrip(':'): {
            'kind': field(line, 'kind', r':[a-z]+'),
            'result': field(line, 'result', r'\{:value :[a-z]+\}'),
        }
        for line in frame_lines if ':result {:value' in line
    }
    assertions = by_event[':assertion']
    stale_index = lines.index(stale)
    if revision == 'before':
        assert 'broken' not in fresh
        assert ':status :fail, :actual (not (= {:value :broken}' in assertions[0]
        assert ':event :frame, :scope :healthy' in lines[stale_index + 2]
    else:
        fresh_index = next(i for i, line in enumerate(lines) if ':result {:value :broken}' in line)
        assert any(':event :ack, :scope :broken' in line for line in lines[stale_index + 1:fresh_index])

    close_assertions = [line for line in assertions if ':status :pass, :actual (= [' in line]
    codes = [int(re.findall(r'\[(\d+) "Studio stopped"\]', line)[-1]) for line in close_assertions]
    assert len(codes) == 2
    assert any(':status :pass, :actual (empty? {})' in line for line in assertions)
    released = Counter(field(line, 'scope', r':[a-z]+') for line in by_event[':release'])
    outcomes = {field(line, 'scope', r':[a-z]+'): field(line, 'outcome', r':[a-z]+')
                for line in by_event[':release']}
    summary, = by_event[':summary']
    return {
        'first': first, 'fresh': fresh, 'codes': codes, 'clients': 0,
        'releases': {scope[1:]: (count, outcomes[scope][1:]) for scope, count in released.items()},
        'passed': int(field(summary, 'pass', r'\d+')),
        'failed': int(field(summary, 'fail', r'\d+')),
        'errors': int(field(summary, 'error', r'\d+')),
    }


def load_trace(content):
    metadata, *events = content.splitlines()
    return {'java': field(metadata, 'java', r'\d+'),
            **{revision: run_observations(events, revision) for revision in ('before', 'after')}}


def record_trace(raw, revisions):
    content = Path(raw).read_text()
    java = re.search(r'; jvm (\d+)\.', content)[1]
    for revision in revisions:
        if not re.fullmatch(r'[0-9a-f]{40}', revision):
            raise ValueError(f'Expected a full commit SHA, got {revision!r}')
    before, after, fork = revisions
    metadata = f'{{:java {java}, :before "{before}", :after "{after}", :afterglow "{fork}"}}'
    events = [line for line in content.splitlines() if line.startswith('{:event ')]
    return '\n'.join([metadata, *events]) + '\n'


def draw_frame(java, rows, revealed):
    image = Image.new('RGB', SIZE, BACKGROUND)
    draw = ImageDraw.Draw(image)

    def write(x, y, label, size, color=TEXT, style='regular', right=None):
        typeface = font(size, style)
        if right is not None and x + draw.textlength(label, font=typeface) > right:
            raise ValueError(f'Text does not fit: {label!r}')
        draw.text((x, y), label, font=typeface, fill=color)

    write(32, 23, 'The shutdown test waits for a fresh projection', 29, style='bold')
    write(33, 65, f'Tolglow #963  ·  Socket trace diagram  ·  Controlled Java {java} replay', 16, MUTED)
    write(COLS[0], 102, 'Observed checkpoint', 16, MUTED, 'bold')
    write(COLS[1], 102, 'Original test', 16, MUTED, 'bold')
    write(COLS[2], 102, 'Revised test', 16, MUTED, 'bold')
    draw.line((28, 127, 972, 127), fill=LINE)

    y = 134
    for ordinal, (title, subtitle, before, after) in enumerate(rows):
        height = 50 if ordinal < 5 else 43
        visible = ordinal < revealed
        shade = (ROW_A if ordinal % 2 == 0 else ROW_B) if visible else PENDING
        draw.rounded_rectangle((28, y, 972, y + height), radius=5, fill=shade)
        if visible:
            write(COLS[0], y + 6, title, 16, style='bold', right=COL_ENDS[0])
            write(COLS[0], y + 27, subtitle, 14, MUTED, right=COL_ENDS[0])
            for i, block in enumerate((before, after), start=1):
                for index, (label, style, color) in enumerate(block):
                    offset = (15 if len(block) == 1 and ordinal < 5 else 7) + index * 21
                    if ordinal == 5:
                        offset = 12
                    write(COLS[i], y + offset, label, 15 if index == 0 else 14,
                          color, style, COL_ENDS[i])
        y += height + 5
    return image


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--record', nargs=4, metavar=('LOG', 'BEFORE', 'AFTER', 'AFTERGLOW'))
    args = parser.parse_args()
    path = ROOT / 'socket-trace.edn'
    content = record_trace(args.record[0], args.record[1:]) if args.record else path.read_text()
    trace = load_trace(content)
    rows = make_rows(trace)
    frames = [draw_frame(trace['java'], rows, visible) for visible in (1, 2, 3, 5, 6)]
    meta = PngImagePlugin.PngInfo()
    meta.add_text('Description', DESCRIPTION)
    frames[-1].save(ROOT / 'scoped-shutdown.png', optimize=True, pnginfo=meta)
    frames[0].save(ROOT / 'scoped-shutdown.gif', save_all=True, append_images=frames[1:],
                   duration=[1400, 1900, 1300, 1600, 2800], loop=0, disposal=2, optimize=True,
                   comment=DESCRIPTION.encode())
    if args.record:
        path.write_text(content)


if __name__ == '__main__':
    main()
