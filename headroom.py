"""Compute timing bounds from the earlier #387 slot projection."""
from __future__ import annotations

import argparse
from bisect import bisect_left
from collections import Counter
import csv
from hashlib import sha256
import json
from pathlib import Path
from statistics import median


def slot_rows(capture_name, capture):
    renders = {r["slot"]: r for r in capture["renders"]}
    wakes = {r["slot"]: r for r in capture["missed-wakes"]}
    attempts = renders | wakes
    ordered = sorted(attempts)
    first = attempts[ordered[0]]
    period = capture["period-ms"]
    origin = first["deadline-ms"] - first["slot"] * period
    window = range(capture["first-slot"], capture["last-slot"] + 1)
    outputs = {r["slot"]: r for r in capture["outputs"]}
    measured = [r["ready-at-ms"] - r["started-at-ms"] for slot, r in renders.items()
                if slot in window and r.get("ready-at-ms") is not None]
    fastest = min(measured)
    points = []
    for slot in window:
        if slot in attempts or outputs.get(slot, {}).get("source") != "held":
            continue
        i = bisect_left(ordered, slot)
        if i == 0 or i == len(ordered):
            continue
        prev_slot, next_slot = ordered[i-1:i+1]
        previous, following = attempts[prev_slot], attempts[next_slot]
        released = previous.get("finished-at-ms", previous["started-at-ms"])
        omitted_deadline = origin + slot * period
        if released >= omitted_deadline:
            continue
        actual_next_start = following["started-at-ms"]
        planned_next_start = max(released, following["start-at-ms"])
        assert planned_next_start <= actual_next_start and prev_slot < slot < next_slot
        single_ready_budget = omitted_deadline - released
        before_recorded_start = min(omitted_deadline, actual_next_start) - released
        before_planned_start = min(omitted_deadline, planned_next_start) - released
        point = {"capture": capture_name, "skipped-slot": slot, "held-source-slot":
                 round((outputs[slot]["source-time-ms"] - origin) / period),
                 "skipped-deadline-ms": omitted_deadline, "prior-slot": prev_slot,
                 "prior-finished-ms": released, "next-slot": next_slot,
                 "next-planned-start-ms": planned_next_start, "next-recorded-start-ms": actual_next_start,
                 "next-recorded-ready-ms": following.get("ready-at-ms"),
                 "next-recorded-finish-ms": following.get("finished-at-ms"),
                 "next-deadline-ms": following["deadline-ms"],
                 "next-recorded-output": outputs.get(next_slot, {}).get("source"),
                 "immediate-start-ready-budget-ms": single_ready_budget,
                 "insert-while-preserving-planned-start-ms": before_planned_start,
                 "insert-while-preserving-recorded-start-ms": before_recorded_start,
                 "insert-fits-fastest-observed-ready": before_recorded_start >= fastest}
        # The actual following render is a workload proxy for the omitted target only.
        if following.get("ready-at-ms") is not None:
            elapsed_ready = following["ready-at-ms"] - actual_next_start
            elapsed_finish = following["finished-at-ms"] - actual_next_start
            point.update({"next-ready-ms-after-skipped-deadline": following["ready-at-ms"] - omitted_deadline,
                          "next-observed-start-to-ready-ms": elapsed_ready,
                          "next-observed-start-to-finish-ms": elapsed_finish,
                          "earlier-target-fits-following-ready-cost": single_ready_budget >= elapsed_ready,
                          "insert-fits-following-ready-cost": before_recorded_start >= elapsed_ready,
                          "serial-repeat-second-ready-minus-deadline-ms":
                          (elapsed_finish + elapsed_ready) - (following["deadline-ms"] - released),
                          "ready-only-repeat-second-ready-minus-deadline-ms":
                          (2 * elapsed_ready) - (following["deadline-ms"] - released)})
        points.append(point)
    return points, fastest


def summarize(points, fastest):
    replacements = [r for r in points if r.get("earlier-target-fits-following-ready-cost")]
    serial_fits = [r for r in replacements if r["serial-repeat-second-ready-minus-deadline-ms"] <= 0]
    before_recorded_start = [r["insert-while-preserving-recorded-start-ms"] for r in points]
    before_planned_start = [r["insert-while-preserving-planned-start-ms"] for r in points]
    return {
        "lead-omissions": len(points), "observed-fastest-start-to-ready-ms": fastest,
        "insert-preserve-recorded-start-median-ms": median(before_recorded_start),
        "insert-preserve-recorded-start-max-ms": max(before_recorded_start),
        "insert-preserve-planned-start-max-ms": max(before_planned_start),
        "insert-using-fastest-observed-ready-fits": sum(r["insert-fits-fastest-observed-ready"] for r in points),
        "insert-using-following-ready-fits": sum(bool(r.get("insert-fits-following-ready-cost")) for r in points),
        "actual-future-result-ready-by-skipped-target": [r["skipped-slot"] for r in points
                                                         if r.get("next-ready-ms-after-skipped-deadline", 1) <= 0],
        "earlier-target-fits-at-following-measured-ready-cost": [r["skipped-slot"] for r in replacements],
        "delivery-at-the-following-target-of-those-replacements":
            Counter(r["next-recorded-output"] for r in replacements),
        "two-same-cost-serial-ready-timestamps-fit": [r["skipped-slot"] for r in serial_fits],
        "distinct-neighbor-gaps-with-serial-fits": sorted({(r["prior-slot"], r["next-slot"]) for r in serial_fits}),
        "two-ready-timestamps-fit-without-first-finish-delay": [
            r["skipped-slot"] for r in replacements if r["ready-only-repeat-second-ready-minus-deadline-ms"] <= 0
        ],
        "closest-serial-repeat": min(replacements, key=lambda r: r["serial-repeat-second-ready-minus-deadline-ms"],
                                     default=None),
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("projection", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    raw = args.projection.read_bytes()
    projection = json.loads(raw)
    summaries, all_points = {}, []
    for arm, capture in projection.items():
        points, fastest = slot_rows(arm, capture)
        all_points.extend(points)
        summaries[arm] = summarize(points, fastest)
    columns = list(dict.fromkeys(key for row in all_points for key in row))
    with (args.output / "headroom.csv").open("w", newline="") as sink:
        writer = csv.DictWriter(sink, columns)
        writer.writeheader()
        writer.writerows(all_points)
    report = {"projection-sha256": sha256(raw).hexdigest(), "arms": summaries}
    (args.output / "results.json").write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    main()
