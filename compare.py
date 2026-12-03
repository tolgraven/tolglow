"""Verify and summarize the four fixed-clock ABBA timing captures."""
import math
import sys
from pathlib import Path

from edn_format import Keyword, loads


ARMS = ('A0', 'B1', 'B2', 'A2')
METRICS = ('spatial-cpu-ms', 'spatial-elapsed-ms', 'cpu-ms', 'tick-ms', 'elapsed-ms', 'bytes')


def key(mapping, label):
    return mapping[Keyword(label)]


def percentiles(values):
    ordered = sorted(values)
    return [ordered[math.ceil(len(ordered) * quantile) - 1] for quantile in (0.50, 0.95, 0.99)]


def cgroup(path):
    return {name: int(value) for name, value in (line.split() for line in path.read_text().splitlines())}


def main(directory):
    captures = {arm: loads((directory / f'{arm}.edn').read_text()) for arm in ARMS}
    workload = key(captures['A0'], 'workload')
    assert all(key(capture, 'workload') == workload for capture in captures.values())
    print(f"Equal workloads and packet SHA-256 across {len(captures)} arms: {key(workload, 'packet-sha256')}")
    print()
    print('| Arm | Spatial CPU p50 / p95 | Spatial wall p50 / p95 | Frame CPU p50 / p95 | Tick wall p50 / p95 | Full elapsed p50 / p95 | Full allocation p50 / p95 | Throttled periods |')
    print('| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |')
    for arm, capture in captures.items():
        rows = key(capture, 'observations')
        assert [key(row, 'frame') for row in rows] == list(range(key(workload, 'warmup'), key(workload, 'warmup') + key(workload, 'samples')))
        cells = []
        for metric in METRICS:
            observed = percentiles([key(row, metric) for row in rows])
            summary = key(key(capture, 'summary'), metric)
            assert observed == [key(summary, label) for label in ('p50', 'p95', 'p99')]
            if metric == 'bytes':
                cells.append(' / '.join(f'{value:,}' for value in observed[:2]))
            else:
                cells.append(' / '.join(f'{value:.3f}' for value in observed[:2]))
        before, after = [cgroup(directory / f'{arm}-cpu-{checkpoint}.txt') for checkpoint in ('before', 'after')]
        cells.append(str(after['nr_throttled'] - before['nr_throttled']))
        print('| ' + ' | '.join([arm, *cells]) + ' |')


if __name__ == '__main__':
    main(Path(sys.argv[1]))
