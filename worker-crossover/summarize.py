#!/usr/bin/env python3
import collections
import json
import statistics
import sys
from pathlib import Path

METRICS = ('finish-cpu-ns', 'full-cpu-ns', 'handoff-to-ready-ns', 'handoff-to-acquire-ns')
root = Path(sys.argv[1]) if len(sys.argv) > 1 else Path(__file__).parent


def sample(rows):
    return '/'.join(f'{value / 1e6:.3f}' for value in
                    (statistics.median(rows), min(rows), max(rows)))


def contrast(rows):
    return ' | '.join(sample([r[k] for r in rows]) for k in METRICS)


def diff(left, right):
    return {k: left[k] - right[k] for k in METRICS}


records = collections.defaultdict(list)
manifest = None
for name in ('short-1', 'short-2', 'bar-gap'):
    lines = [json.loads(line) for line in (root / f'{name}.jsonl').read_text().splitlines()]
    config, proof = lines[0], lines[-1]
    if manifest is None:
        manifest = config['input-manifest']
    assert config['input-manifest'] == manifest
    assert proof['checked-callbacks'] == 6 * (len(lines) - 2)
    for item in lines[1:-1]:
        assert item['run'] == name
        item['full-cpu-ns'] = next(j['finish-cpu-ns'] for j in item['jobs'] if j['id'] == 'full')
        records[(name, item['bpm'])].append(item)
    print(name, 'exact callbacks', proof['checked-callbacks'], 'clock-anchor drift ns',
          proof['clock-anchor-drift-ns'], 'JFR events', proof['jfr-event-counts'])

print('\nAll values in ms, median/min/max. Negative delta means the left arm is faster.')
print('row | finish CPU | full job CPU | handoff to final ready | handoff to acquire')
for (name, bpm), rows in sorted(records.items()):
    print(f'\n{name} {bpm:g} BPM, {len(rows)} six-job batches')
    groups = collections.defaultdict(dict)
    for row in rows:
        key = (row['input'], row['position'])
        assert key not in groups[row['pair']]
        groups[row['pair']][key] = row
    assert all(len(pair) == 4 for pair in groups.values())
    for number, observations in groups.items():
        first_input = 1 + ((number + (name == 'short-2') + (bpm == 180)) % 2)
        other_input = 3 - first_input
        assert list(observations) == [(first_input, 'fresh'), (other_input, 'reused'),
                                     (other_input, 'fresh'), (first_input, 'reused')]
    for i in (1, 2):
        for position in ('fresh', 'reused'):
            print(f'input {i} {position} |', contrast([p[i, position] for p in groups.values()]))
        print(f'input {i} fresh minus reused |',
              contrast([diff(p[i, 'fresh'], p[i, 'reused']) for p in groups.values()]))
    for position in ('fresh', 'reused'):
        print(f'{position} input 1 minus input 2 |',
              contrast([diff(p[1, position], p[2, position]) for p in groups.values()]))
    print('observed idle', sample([r['idle-ns'] for r in rows]))
    print('batches overlapping GC / compilation',
          sum(bool(r['events'].get('jdk.GCPhasePause')) for r in rows),
          sum(bool(r['events'].get('jdk.Compilation')) for r in rows))
    for row in sorted(rows, key=lambda r: r['handoff-to-ready-ns'], reverse=True)[:2]:
        print('slow batch', row['pair'], row['input'], row['position'], row['order'],
              'finish/acquire/handoff', *[round(row[k] / 1e6, 4) for k in
                                        ('finish-cpu-ns', 'handoff-to-acquire-ns', 'handoff-to-ready-ns')],
              row['events'])
