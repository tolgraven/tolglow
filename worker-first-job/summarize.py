#!/usr/bin/env python3
import collections
import json
import statistics
import sys
from pathlib import Path

root = Path(sys.argv[1]) if len(sys.argv) > 1 else Path(__file__).parent
standard = ['bass', 'bass-fine', 'full', 'low-mid', 'mid', 'sub']
swapped = ['full', 'bass-fine', 'bass', 'low-mid', 'mid', 'sub']
inputs = [(70, 1), (70, 2), (180, 1), (180, 2)]
rows = []
by_pair = collections.defaultdict(list)
by_condition = collections.defaultdict(list)
manifest = None
for run, rotation in [('ordinal-1', 0), ('ordinal-2', 1)]:
    data = [json.loads(line) for line in (root / (run + '.jsonl')).read_text().splitlines()]
    config, proof = data[0], data[-1]
    if manifest is None:
        manifest = config['input-manifest']
    assert config['input-manifest'] == manifest
    assert config['rotation'] == rotation and config['callback-orders'] == {'bass': standard, 'full': swapped}
    assert len(data) - 2 == config['rounds-per-input'] * 8
    assert proof['checked-callbacks'] == (len(data) - 2) * 6
    for index, row in enumerate(data[1:-1]):
        position = index // 2
        round_no, lane = divmod(position, 4)
        cell = (lane + round_no + rotation) % 4
        order = ['bass', 'full'] if (round_no + cell + rotation) % 2 == 0 else ['full', 'bass']
        assert (row['bpm'], row['bar']) == inputs[cell] and row['round'] == round_no
        assert row['chronology'] == order and row['first'] == order[index % 2]
        assert [job['id'] for job in row['jobs']] == (standard if row['first'] == 'bass' else swapped)
        assert [job['ordinal'] for job in row['jobs']] == list(range(1, 7))
        row['run'] = run
        row['cpu'] = {job['id']: job['finish-cpu-ns'] for job in row['jobs']}
        assert row['finish-cpu-ns'] == sum(row['cpu'].values())
        assert row['handoff-to-ready-ns'] == sum(row[key] for key in (
            'handoff-to-acquire-ns', 'acquire-to-first-ns', 'between-finishes-ns',
            'finish-cpu-ns', 'finish-wall-minus-cpu-ns'))
        by_pair[(run, row['bpm'], row['bar'], round_no)].append(row)
        by_condition[(run, row['bpm'], row['bar'], row['first'])].append(row)
        rows.append(row)
    print(run, 'callbacks', proof['checked-callbacks'], 'anchor drift ns', proof['clock-anchor-drift-ns'],
          'JFR', proof['jfr-event-counts'])


def ms(ns):
    return f'{ns / 1e6:.3f}'


def median_span(values):
    return '/'.join(ms(v) for v in [statistics.median(values), statistics.quantiles(values, n=4)[0],
                                   statistics.quantiles(values, n=4)[2]])


def paired_differences(pair):
    by_first = {r['first']: r for r in pair}
    stock, swap = by_first['bass'], by_first['full']
    return {'bass': stock['cpu']['bass'] - swap['cpu']['bass'],
            'full': swap['cpu']['full'] - stock['cpu']['full'],
            'bass-fine': swap['cpu']['bass-fine'] - stock['cpu']['bass-fine'],
            'batch': swap['finish-cpu-ns'] - stock['finish-cpu-ns']}


print('\nPaired CPU differences in ms. Median / Q1 / Q3. Bass and full are first minus third.')
print('Control bass-fine and batch are swapped order minus standard order.')
print('condition | bass | full | bass-fine control | batch')
metrics = ('bass', 'full', 'bass-fine', 'batch')
strata = collections.defaultdict(list)
for (run, bpm, bar, _), pair in by_pair.items():
    strata[(run, bpm, bar)].append(paired_differences(pair))
for desc, pairs in sorted(strata.items()):
    print(*desc, '|', ' | '.join(median_span([p[k] for p in pairs]) for k in metrics))
pooled = [p for pairs in strata.values() for p in pairs]
print('all', len(pooled), 'pairs |', ' | '.join(median_span([p[k] for p in pooled]) for k in metrics))
print('positive pairs |', ' | '.join(str(sum(p[k] > 0 for p in pooled)) for k in metrics))

median_cpu = {key: {band: statistics.median(r['cpu'][band] for r in items) for band in standard}
              for key, items in by_condition.items()}
for r in rows:
    m = median_cpu[(r['run'], r['bpm'], r['bar'], r['first'])]
    r['excess'] = {band: r['cpu'][band] - m[band] for band in standard}

print('\nJob CPU over its matching run/tempo/bar/order median by at least 0.5, 1 or 2 ms.')
print('band | position | sample count | +0.5/+1/+2 counts | largest excess (ms)')
for band in standard:
    for ordinal in sorted({order.index(band)+1 for order in [standard, swapped]}):
        selected = [r['excess'][band] for r in rows if (standard if r['first']=='bass' else swapped)[ordinal-1] == band]
        print(f'{band} | {ordinal} | {len(selected)} |', '/'.join(str(sum(v >= t for v in selected))
              for t in [500000, 1000000, 2000000]), '|', ms(max(selected)))

print('\nSlowest batch readiness and CPU rows. Entries show milliseconds.')
print('run bpm bar round first | ready | pre-acquire | acquire-to-first | finish CPU | bass CPU | full CPU | dominant CPU excess | event overlaps')
for metric in ['handoff-to-ready-ns', 'finish-cpu-ns']:
    print(metric)
    for r in sorted(rows, key=lambda item: item[metric], reverse=True)[:5]:
        top = max(r['excess'], key=r['excess'].get)
        print(r['run'], r['bpm'], r['bar'], r['round'], r['first'], '|', ' | '.join(ms(r[k]) for k in
              ['handoff-to-ready-ns', 'handoff-to-acquire-ns', 'acquire-to-first-ns', 'finish-cpu-ns']),
              '|', ms(r['cpu']['bass']), '|', ms(r['cpu']['full']), '|', top, ms(r['excess'][top]), '|', r['events'])
print('over 5.8 ms ready', sum(r['handoff-to-ready-ns'] > 5800000 for r in rows), 'finish CPU',
      sum(r['finish-cpu-ns'] > 5800000 for r in rows), 'batches overlapping compilation',
      sum('jdk.Compilation' in r['events'] for r in rows), 'GC pause', sum('jdk.GCPhasePause' in r['events'] for r in rows))
