"""Join the archived #387 producer and publisher clocks without running a show."""
from __future__ import annotations

import argparse
from bisect import bisect_left
from collections import Counter, defaultdict
from collections.abc import Mapping, Sequence
import csv
from hashlib import sha256
import json
from math import ceil, floor
from pathlib import Path


ARMS = ("default", "producer-stages", "producer-stages-repeat", "stages-and-gc")
RENDER_FIELDS = ("slot", "deadline-ms", "start-at-ms", "started-at-ms", "ready-at-ms",
                 "finished-at-ms", "wake-lag-ms", "lead-ms")
OUTPUT_FIELDS = ("slot", "deadline-ms", "started-at-ms", "sent-at-ms", "sink-at-ms",
                 "sent-by-ms", "finished-at-ms", "source", "source-time-ms", "frame-id",
                 "expired-before-send?", "safety-output?", "failed?")
STAGES = ("spatial", "engine", "resolve-frame", "complete")
SEGMENTS = ("target-to-publish-start", "publish-start-to-sent", "sent-to-driver",
            "driver-to-sink", "sink-to-send-return", "send-return-to-publish-finish")


def read_raw(path):
    from edn_format import Keyword, loads

    def plain(value):
        if isinstance(value, Keyword):
            return value.name
        if isinstance(value, Mapping):
            return {plain(k): plain(v) for k, v in value.items()}
        if isinstance(value, Sequence) and not isinstance(value, str):
            return [plain(item) for item in value]
        return value

    def select(row, keys):
        return {key: row[key] for key in keys if key in row}

    raw = path.read_bytes()
    capture = plain(loads(raw.decode()))
    projected = select(capture, ("first-slot", "last-slot", "period-ms", "source-revisions",
                                 "environment", "frame-stage-receipts", "gc-pauses"))
    projected["original-sha256"] = sha256(raw).hexdigest()
    projected["summary"] = select(capture["summary"], (
        "completed-renders", "ready-for-deadline", "source-counts", "sent", "no-producer-row",
        "expired-before-send", "publisher-skipped-slots", "incomplete-packets",
    ))
    projected["renders"] = [select(row, RENDER_FIELDS) | {"effect-sampling": [
        select(effect, ("effect-id", "outcome", "calls-this-render"))
        for effect in row.get("effect-sampling", {}).values()
        if effect["effect-id"] == "spatial"
    ]} for row in capture["renders"]]
    projected["missed-wakes"] = [select(row, RENDER_FIELDS) for row in capture["missed-wakes"]]
    projected["outputs"] = [select(row, OUTPUT_FIELDS) | select(row.get("transport", {}), (
        "driver-at-ms", "universes", "incomplete-universes",
    )) for row in capture["outputs"]]
    return projected


def quantile(values, fraction):
    values = sorted(values)
    return values[ceil(len(values) * fraction) - 1]


def difference(row, lo, hi):
    return row[hi] - row[lo] if row.get(lo) is not None and row.get(hi) is not None else None


def timing_segments(output):
    marks = ("deadline-ms", "started-at-ms", "sent-at-ms", "driver-at-ms", "sink-at-ms",
             "sent-by-ms", "finished-at-ms")
    measured = {name: difference(output, a, b)
                for name, a, b in zip(SEGMENTS, marks[:-1], marks[1:], strict=True)}
    assert all(value is None or value >= 0 for value in measured.values()), output
    return measured


def gc_overlap(gc, start, end):
    if gc.get("status") != "aligned" or start is None or end is None:
        return None
    left, right = start * 1e6, end * 1e6
    covered_from, covered_to = gc["clock"]["coverage-ns"]
    if not covered_from <= floor(left) <= ceil(right) <= covered_to:
        return None
    low, high = gc["clock"]["offset-ns"]

    def intersect(frame_start, frame_end, start_shift, end_shift):
        intervals = ((max(frame_start, pause["start-ns"] + start_shift),
                      min(frame_end, pause["end-ns"] + end_shift)) for pause in gc["pauses"])
        total, previous_end = 0, frame_start
        for a, b in sorted((a, b) for a, b in intervals if a < b):
            total += max(0, b - max(previous_end, a))
            previous_end = max(previous_end, b)
        return total / 1e6

    return {"lower-ms": intersect(ceil(left), floor(right), high, low),
            "upper-ms": intersect(floor(left), ceil(right), low, high)}


def attempts_by_slot(blob):
    attempts = {r["slot"]: r | {"attempt": "render"} for r in blob["renders"]}
    wakes = {r["slot"]: r | {"attempt": "missed-wake"} for r in blob["missed-wakes"]}
    assert not (attempts.keys() & wakes.keys())
    return attempts | wakes


def summarize(blob):
    lo, hi, period = (blob[k] for k in ("first-slot", "last-slot", "period-ms"))
    producer = attempts_by_slot(blob)
    targets = sorted(producer)
    first = producer[targets[0]]
    origin = first["deadline-ms"] - first["slot"] * period
    publisher = {o["slot"]: o for o in blob["outputs"]}
    assert len(publisher) == len(blob["outputs"])
    before = dict(zip(sorted(publisher)[1:], sorted(publisher)[:-1], strict=True))
    finite_sources = defaultdict(list)
    for slot, row in publisher.items():
        if row.get("sink-at-ms") is not None and not row.get("safety-output?"):
            finite_sources[row.get("source-time-ms")].append(slot)
    raw_stages = {row["frame"]["slot"]: {s["stage"]: s for s in row["spans"]}
                  for row in blob.get("frame-stage-receipts", [])}
    metrics = defaultdict(list)
    pairs = set()
    rows = []

    for slot in range(lo, hi + 1):
        r, o = producer.get(slot), publisher.get(slot, {})
        deadline = origin + slot * period
        point = {"slot": slot, "deadline-ms": deadline}
        if r:
            point.update({"producer-start-ms": r["started-at-ms"],
                          "producer-finish-ms": r.get("finished-at-ms"),
                          "producer-ready-ms": r.get("ready-at-ms"),
                          "producer-wake-lag-ms": difference(r, "start-at-ms", "started-at-ms")})
            if r["attempt"] == "missed-wake":
                category = "missed-wake"
            elif r.get("ready-at-ms") is None:
                category = "no-completion"
            else:
                category = "ready" if r["ready-at-ms"] <= r["deadline-ms"] else "late-completion"
                delivered = finite_sources[r["deadline-ms"]]
                if category == "late-completion":
                    assert not delivered, (slot, delivered)
                point.update({"source-delivery-slots": " ".join(map(str, delivered)),
                              "producer-ready-minus-target-ms": r["ready-at-ms"] - deadline})
                for item in r.get("effect-sampling", []):
                    point["spatial-effect-outcome"] = item.get("outcome")
                    point["spatial-effect-calls"] = item.get("calls-this-render")
        else:
            i = bisect_left(targets, slot)
            category = "unbracketed"
            if 0 < i < len(targets):
                previous, following = (producer[targets[j]] for j in (i-1, i))
                release = previous["finished-at-ms"] if previous["attempt"] == "render" else previous["started-at-ms"]
                expected = max(previous["slot"] + 1, ceil((release + following["lead-ms"] - origin) / period))
                assert expected == following["slot"], (previous, following, expected)
                pairs.add((previous["slot"], following["slot"]))
                category = "previous-attempt-over-target" if release >= deadline else "reserved-lead"
                point.update({"previous-target-slot": previous["slot"], "previous-release-ms": release,
                              "previous-ready-ms": previous.get("ready-at-ms"),
                              "next-target-slot": following["slot"], "next-lead-ms": following["lead-ms"],
                              "next-target-start-ms": following["started-at-ms"],
                              "next-target-started-by-deadline": following["started-at-ms"] <= deadline})
        for stage in STAGES:
            span = raw_stages.get(slot, {}).get(stage)
            if span:
                point[f"{stage}-wall-ms"] = difference(span, "start-ns", "end-ns") / 1e6
                point[f"{stage}-thread-cpu-ms"] = span["thread-cpu-ns"] / 1e6
        scope = gc_overlap(blob.get("gc-pauses", {}), point.get("producer-start-ms"), point.get("producer-ready-ms"))
        if scope is not None:
            point.update({f"producer-gc-{k}": v for k, v in scope.items()})
        has_sink = o.get("sink-at-ms") is not None
        outcome = ("no-publisher-attempt" if not o else
                   "expired-before-send" if o.get("expired-before-send?") and not has_sink else
                   o.get("source", "unclassified") if has_sink else "publisher-attempt-without-sink")
        point.update({"producer": category, "publisher": outcome,
                      "publisher-expired-before-send": o.get("expired-before-send?"),
                      "publisher-safety-output": o.get("safety-output?"),
                      "publisher-failed": o.get("failed?"), "sink-source-slot": None,
                      "sink-frame-id": o.get("frame-id"), "sink-at-ms": o.get("sink-at-ms"),
                      "publisher-start-ms": o.get("started-at-ms"),
                      "publisher-finish-ms": o.get("finished-at-ms"),
                      "publisher-sent-at-ms": o.get("sent-at-ms"),
                      "publisher-sent-by-ms": o.get("sent-by-ms"),
                      "driver-at-ms": o.get("driver-at-ms")})
        if has_sink:
            assert o["universes"] == 18 and o.get("incomplete-universes") is None
            source = o.get("source-time-ms")
            if source is not None:
                point["sink-source-slot"] = round((source-origin) / period)
            if outcome == "current":
                assert category == "ready" and point["sink-source-slot"] == slot
            point["target-to-sink-ms"] = o["sink-at-ms"] - deadline
            for name, value in timing_segments(o).items():
                point[f"{name}-ms"] = value
                metrics[name].append((value, slot))
            previous_output = publisher.get(before.get(slot), {})
            if previous_output.get("sent-by-ms") is not None and not previous_output["expired-before-send?"]:
                guard = max(0, previous_output["sent-by-ms"] + period/2 - deadline)
                point["known-publisher-spacing-ms"] = guard
                point["publish-start-after-known-guards-ms"] = o["started-at-ms"] - deadline - guard
        rows.append(point)

    summary = blob["summary"]
    assert sum(r["producer"] in ("ready", "late-completion") for r in rows) == summary["completed-renders"]
    assert sum(r["producer"] == "ready" for r in rows) == summary["ready-for-deadline"]
    assert sum(r["slot"] not in producer or producer[r["slot"]]["attempt"] == "missed-wake"
               for r in rows) == summary["no-producer-row"]
    counts = Counter(r["publisher"] for r in rows if r["sink-at-ms"] is not None)
    assert counts == summary["source-counts"], (counts, summary)
    assert counts.total() == summary["sent"]
    assert sum(r["publisher"] == "no-publisher-attempt" for r in rows) == summary["publisher-skipped-slots"]
    assert sum(bool(r["publisher-expired-before-send"]) for r in rows) == summary["expired-before-send"]
    segments = {}
    for name, samples in metrics.items():
        values = [value for value, _ in samples]
        maximum, max_slot = max(samples)
        segments[name] = {"p50-ms": quantile(values, .50), "p95-ms": quantile(values, .95),
                          "p99-ms": quantile(values, .99), "max-ms": maximum, "max-slot": max_slot}
    late = [row for row in rows if row["producer"] == "late-completion" and "engine-wall-ms" in row]
    return rows, {
        "slots": len(rows), "bracketed-producer-gaps": len(pairs),
        "outcomes": {publish: Counter(r["producer"] for r in rows if r["publisher"] == publish)
                     for publish in sorted({r["publisher"] for r in rows})},
        "reserved-lead-next-target-already-started": sum(r.get("next-target-started-by-deadline", False)
                                                         for r in rows if r["producer"] == "reserved-lead"),
        "prior-render-not-ready-on-skipped-target": sum(
            r.get("previous-ready-ms") is not None and r["previous-ready-ms"] >= r["deadline-ms"]
            for r in rows if r["producer"] == "previous-attempt-over-target"
        ),
        "late-largest-stage-wall": Counter(max(STAGES, key=lambda stage: r[f"{stage}-wall-ms"]) for r in late),
        "spatial-effect-outcomes": {category: Counter(r.get("spatial-effect-outcome", "unobserved")
                                                        for r in rows if r["producer"] == category)
                                    for category in ("ready", "late-completion")},
        "publisher-stage-ms": segments,
        "cold-expiries": [o for slot, o in publisher.items()
                          if slot < lo and o.get("expired-before-send?")],
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    source = parser.add_mutually_exclusive_group(required=True)
    source.add_argument("--edn-directory", type=Path)
    source.add_argument("--projection", type=Path)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    if args.edn_directory:
        captures = {arm: read_raw(args.edn_directory / f"{arm}.edn") for arm in ARMS}
        (args.output / "capture-timestamps.json").write_text(json.dumps(captures, separators=(",", ":")) + "\n")
    else:
        captures = json.loads(args.projection.read_text())
    summary, all_rows = {}, []
    for arm in ARMS:
        rows, summary[arm] = summarize(captures[arm])
        all_rows.extend({"capture": arm} | row for row in rows)
    columns = list(dict.fromkeys(key for row in all_rows for key in row))
    with (args.output / "slots.csv").open("w", newline="") as sink:
        writer = csv.DictWriter(sink, columns)
        writer.writeheader()
        writer.writerows(all_rows)
    (args.output / "summary.json").write_text(json.dumps(summary, indent=2) + "\n")


if __name__ == "__main__":
    main()
