"""Compare two #831 capture runs while keeping their revision provenance."""
import hashlib
import json
import sys
from pathlib import Path


def read_capture(path):
    raw = Path(path).read_bytes()
    data = json.loads(raw)
    identity = {
        "tolglow-revision": data["tolglow-revision"],
        "afterglow-revision": data["afterglow-revision"],
        "json-sha256": hashlib.sha256(raw).hexdigest(),
    }
    return data, identity


def compare(previous, current):
    old, old_id = read_capture(previous)
    new, new_id = read_capture(current)
    old_cases = {case["name"]: case for case in old["cases"]}
    new_cases = {case["name"]: case for case in new["cases"]}
    assert list(old_cases) == list(new_cases), "Expected the same ordered scenarios"

    report = {"previous": old_id, "current": new_id, "scenarios": []}
    for name in old_cases:
        before, after = old_cases[name], new_cases[name]
        old_packets, new_packets = before["packets"], after["packets"]
        old_ticks, new_ticks = before["records"], after["records"]
        summary = {
            "name": name,
            "packet-counts": [len(old_packets), len(new_packets)],
            "tick-counts": [len(old_ticks), len(new_ticks)],
            "encoded-packets-identical": old_packets == new_packets,
            "tick-times-actions-proposals-and-receipts-identical": old_ticks == new_ticks,
            "scenario-metadata-identical": (
                {k: v for k, v in before.items() if k not in {"packets", "records"}}
                == {k: v for k, v in after.items() if k not in {"packets", "records"}}
            ),
        }
        if old_ticks != new_ticks:
            summary["changed-fields-by-tick"] = [
                {"tick": index, "fields": sorted(key for key in left.keys() | right.keys()
                                                if left.get(key) != right.get(key))}
                for index, (left, right) in enumerate(zip(old_ticks, new_ticks))
                if left != right
            ]
        if old_packets != new_packets:
            summary["changed-packet-indices"] = [
                index for index, (left, right) in enumerate(zip(old_packets, new_packets))
                if left != right
            ]
        report["scenarios"].append(summary)
    return report


if __name__ == "__main__":
    print(json.dumps(compare(*sys.argv[1:]), indent=2))
