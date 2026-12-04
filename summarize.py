#!/usr/bin/env python3
"""Verify capture hashes and summarize paired thread-counter measurements."""
import collections
import pathlib
import statistics
import sys


def median(values):
    return statistics.median(values)


def main(paths):
    measurements = collections.defaultdict(dict)
    captures = collections.defaultdict(dict)
    owner_totals = collections.defaultdict(dict)
    arms = {}
    for path in paths:
        for line in path.read_text().splitlines():
            fields = line.split("\t")
            if fields[0] == "measure":
                _, fork, arm, scope, count, mix, round_id, operations, cpu, allocated = fields
                key = scope, int(count), mix
                observations = measurements[key]
                position = int(fork), int(round_id)
                if position in observations:
                    raise ValueError((path, key, position, "duplicate measurement"))
                total_cpu, total_bytes = int(cpu), int(allocated)
                observations[position] = (total_cpu / int(operations), total_bytes / int(operations))
                if scope in {"owner-dwell", "owner-due"}:
                    totals = owner_totals["owner-post-intake", int(count), mix]
                    previous_cpu, previous_bytes = totals.get(position, (0, 0))
                    totals[position] = previous_cpu + total_cpu, previous_bytes + total_bytes
                arms[int(fork)] = arm
            elif fields[0] == "equal":
                _, fork, arm, scope, count, mix, frames, hash_value = fields
                case = scope, int(count), mix
                if int(fork) in captures[case]:
                    raise ValueError((path, case, fork, "duplicate capture"))
                captures[case][int(fork)] = int(frames), hash_value
    if len(captures) != 7 or len(measurements) != 18:
        raise ValueError(("Expected all capture and measurement cases", len(captures), len(measurements)))
    measurements.update(owner_totals)
    ordered_forks = sorted(arms)
    if len(ordered_forks) < 2 or len(ordered_forks) % 2:
        raise ValueError(("Expected an even number of forks", arms))
    pairs = []
    for left, right in zip(ordered_forks[::2], ordered_forks[1::2]):
        if {arms[left], arms[right]} != {"stock", "guard"}:
            raise ValueError(("Every neighboring pair must have both arms", left, right))
        pairs.append((left, right) if arms[left] == "stock" else (right, left))
    for case, results in sorted(captures.items()):
        if sorted(results) != ordered_forks or len(set(results.values())) != 1:
            raise ValueError(("Different capture counts or SHA-256", case, results))
    total_frames = sum(next(iter(results.values()))[0] for results in captures.values())
    print(f"Each fork captured {total_frames} matching frames across {len(captures)} workflows.")
    print()
    print("| Scope | Queued | Mix | Pairs | Stock bytes/op | Guard bytes/op | Paired Δ bytes/op | Stock CPU µs/op | Guard CPU µs/op | Paired Δ CPU µs/op | Median Δ CPU µs/op by fork pair |")
    print("| --- | ---: | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | --- |")
    mix_order = {"no-held": 0, "mixed": 1, "all-held": 2}
    for (scope, count, mix), observations in sorted(measurements.items(), key=lambda item: (item[0][0], item[0][1], mix_order[item[0][2]])):
        stock, guard = [], []
        cpu_pair_medians = []
        for stock_fork, guard_fork in pairs:
            stock_rows = {round_id: values for (fork, round_id), values in observations.items() if fork == stock_fork}
            guard_rows = {round_id: values for (fork, round_id), values in observations.items() if fork == guard_fork}
            if stock_rows.keys() != guard_rows.keys() or not stock_rows:
                raise ValueError((scope, count, mix, stock_fork, guard_fork))
            order = sorted(stock_rows)
            stock.extend(stock_rows[i] for i in order)
            guard.extend(guard_rows[i] for i in order)
            cpu_pair_medians.append(median(guard_rows[i][0] - stock_rows[i][0] for i in order) / 1000)
        stock_cpu = median(cpu for cpu, _ in stock) / 1000
        guard_cpu = median(cpu for cpu, _ in guard) / 1000
        stock_bytes = median(b for _, b in stock)
        guard_bytes = median(b for _, b in guard)
        delta_cpu = median(g[0] - s[0] for s, g in zip(stock, guard)) / 1000
        delta_bytes = median(g[1] - s[1] for s, g in zip(stock, guard))
        cpu_pairs = ", ".join(f"{value:+.3f}" for value in cpu_pair_medians)
        print(f"| {scope} | {count} | {mix} | {len(stock)} | {stock_bytes:,.1f} | {guard_bytes:,.1f} | {delta_bytes:+,.1f} | {stock_cpu:,.3f} | {guard_cpu:,.3f} | {delta_cpu:+,.3f} | {cpu_pairs} |")


if __name__ == "__main__":
    main([pathlib.Path(arg) for arg in sys.argv[1:]])
