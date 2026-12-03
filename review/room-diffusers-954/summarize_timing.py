#!/usr/bin/env python3
import json
import statistics
import sys
from pathlib import Path


def percentile(values, fraction):
    ordered = sorted(values)
    return round(ordered[min(len(ordered) - 1, int(fraction * len(ordered)))], 3) if ordered else None


for arm in json.loads(Path(sys.argv[1]).read_text()):
    name = arm['arm']
    samples = arm['measurement']
    submitted = samples['submitted']
    accepted = samples['accepted']
    messages = samples['messages']
    intervals = [b['at'] - a['at'] for a, b in zip(accepted, accepted[1:])]
    seen = {row['frame'] for row in accepted}
    print(name, json.dumps({
        'submitted': len(submitted),
        'distinct_source_frames_presented': len(seen),
        'accepted_presentations': len(accepted),
        'accepted_in_final_drain': len(samples.get('drained', [])),
        'presented_fps': round(1000 / statistics.mean(intervals), 2) if intervals else None,
        'present_interval_ms_p50': percentile(intervals, 0.50),
        'present_interval_ms_p95': percentile(intervals, 0.95),
        'submit_lateness_ms_p95': percentile([row['lateness'] for row in submitted], 0.95),
        'main_update_ms_p95': percentile([row['compute'] for row in submitted], 0.95),
        'worker_post_message_ms_p95': percentile([row['ms'] for row in messages], 0.95),
        'transfer_bytes_per_message': sorted({row['bytes'] for row in messages}),
        'fixture_map_rows_per_message': sorted({row['valueRows'] for row in messages}),
    }))
