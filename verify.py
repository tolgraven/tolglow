"""Validate the controlled comparison and write key receipts from the two captures."""
import base64
import hashlib
import json
import sys
from pathlib import Path


def read_capture(path):
    capture = json.loads(path.read_text())
    case, = capture["cases"]
    assert case["name"] == "linked-knob" and case["bpm"] == 120
    assert case["meter"] == {"beats-per-bar": 4, "bars-per-phrase": 4}
    assert (case["universe"], case["channel"]) == (1, 1)
    packets = case["packets"]
    for index, entry in enumerate(packets):
        raw = base64.b64decode(entry["artdmx-base64"], validate=True)
        assert raw[:10] == b"Art-Net\x00\x00P"
        assert len(raw) == entry["length"] == 18 + int.from_bytes(raw[16:18], "big")
        assert int.from_bytes(raw[14:16], "little") + 1 == entry["universe"] == 1
        assert raw[12] == entry["sequence-byte"] and index == entry["index"]
        assert raw[18] == entry["channel-1"]
    for row in case["records"]:
        packet = packets[row["last-packet-index"]]
        assert packet["logical-ms"] <= row["logical-ms"]
        assert packet["channel-1"] == row["channel-1"]
        assert abs(row["beat"] - row["logical-ms"] / 500) < 1e-7
    return capture, case


def keys_of(row):
    return row["logical-ms"], row["beat"], row["action"], row.get("proposal")


def turn_receipts(case):
    return {r["action"]: r for r in case["records"] if r["action"].endswith("-turn")}


def samples(case, after, before):
    return [r["channel-1"] for r in case["records"] if after <= r["logical-ms"] < before]


def verify(base_path, candidate_path):
    base_capture, base = read_capture(base_path)
    cand_capture, cand = read_capture(candidate_path)
    assert base_capture["tolglow-revision"] != cand_capture["tolglow-revision"]
    fork = "dde534b4618eab0747e04ef53177df9b087c9127"
    assert base_capture["afterglow-revision"] == cand_capture["afterglow-revision"] == fork
    p1, p2 = base["packets"], cand["packets"]
    assert [keys_of(row) for row in base["records"]] == [keys_of(row) for row in cand["records"]]
    bp, cp = turn_receipts(base), turn_receipts(cand)
    assert bp["third-turn"]["receipt"]["status"] == "accepted"
    refused = cp["third-turn"]["receipt"]
    assert (refused["status"], refused["code"]) == ("rejected", "rate-limited")
    assert refused["details"]["bar"] == 0 and refused["details"]["limit"] == 2
    link = next(r["proposal"] for r in cand["records"] if r["action"] == "link-knob")
    assert refused["details"]["destination"] == {
        "target": "param", "instance-id": link["instance-id"], "param": link["param"]
    }
    first_divergence = bp["third-turn"]["logical-ms"]
    next_bar = bp["next-bar-turn"]["logical-ms"]
    assert first_divergence < next_bar and abs(bp["next-bar-turn"]["beat"] - 4) < 1e-7
    common_packets = [r for r in p1 if r["logical-ms"] < first_divergence]
    assert common_packets == [r for r in p2 if r["logical-ms"] < first_divergence]
    assert [bp[k]["receipt"]["status"] for k in ("first-turn", "second-turn", "next-bar-turn")] == ["accepted"] * 3
    assert [cp[k]["receipt"]["status"] for k in ("first-turn", "second-turn", "next-bar-turn")] == ["accepted"] * 3
    before_base = samples(base, first_divergence, next_bar)
    before_cand = samples(cand, first_divergence, next_bar)
    after_base = samples(base, next_bar, 2800)
    after_cand = samples(cand, next_bar, 2800)
    assert before_base[0] < before_base[-1] == 229
    assert before_cand[0] > before_cand[-1] == 26
    assert len(set(before_cand)) >= 4
    assert after_base[0] > after_base[-1] == 140
    assert after_cand[0] < after_cand[-1] == 140
    assert len(set(after_cand)) >= 5
    summary = {
        "baseline": {
            "tolglow": base_capture["tolglow-revision"],
            "capture-sha256": hashlib.sha256(base_path.read_bytes()).hexdigest(),
            "packets-validated": len(p1),
            "turns": bp,
            "channel-1-third-turn-through-end-of-bar": before_base,
            "channel-1-next-bar": after_base,
        },
        "candidate": {
            "tolglow": cand_capture["tolglow-revision"],
            "capture-sha256": hashlib.sha256(candidate_path.read_bytes()).hexdigest(),
            "packets-validated": len(p2),
            "turns": cp,
            "channel-1-third-turn-through-end-of-bar": before_cand,
            "channel-1-next-bar": after_cand,
        },
        "afterglow": base_capture["afterglow-revision"],
        "identical-artdmx-packets-before-third-turn": len(common_packets),
        "identical-proposals-and-logical-time": True,
    }
    return summary, base, cand


if __name__ == "__main__":
    baseline_file, candidate_file, summary_file = map(Path, sys.argv[1:])
    result, _, _ = verify(baseline_file, candidate_file)
    summary_file.write_text(json.dumps(result, indent=2) + "\n")
    for arm in ("baseline", "candidate"):
        print(arm, result[arm]["packets-validated"], "ArtDMX packets verified")
        print("third turn through bar", result[arm]["channel-1-third-turn-through-end-of-bar"])
        print("next bar", result[arm]["channel-1-next-bar"])
