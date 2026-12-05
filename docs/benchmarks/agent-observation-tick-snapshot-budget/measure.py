"""Validate and measure exact observation wires with the cached pinned tokenizers."""
import argparse
import gzip
import hashlib
import json
import os
from math import ceil
from pathlib import Path

from jsonschema import Draft202012Validator
from tokenizers import Tokenizer, __version__ as tokenizers_version

proof = Path(__file__).resolve().parent
cache = Path(os.environ.get("TOL849_TOKENIZER_CACHE", "/tmp/tol849-tokenizer-qa/fresh-cache"))
candidate = Path(os.environ.get("TOL849_CANDIDATE", "/workspace/worktrees/tolglow-849-tick-snapshot-budget"))
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--trace", type=Path, default=proof / "trace.json")
parser.add_argument("--schema", type=Path, default=candidate / "resources/agent/observation.schema.json")
parser.add_argument("--pins", type=Path, default=proof / "model-pins.json")
parser.add_argument("--output", type=Path, default=proof / "tokenizer-report.json")
args = parser.parse_args()
schema_path = args.schema
trace_path = args.trace
manifest_path = args.pins


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


trace_bytes = trace_path.read_bytes()
if trace_path.suffix == ".gz":
    trace_bytes = gzip.decompress(trace_bytes)
trace = json.loads(trace_bytes)
schema = json.loads(schema_path.read_text(encoding="utf-8"))
Draft202012Validator.check_schema(schema)
validate = Draft202012Validator(schema).validate
manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
assert tokenizers_version == "0.22.2"
report = {
    "tokenizers": tokenizers_version,
    "trace_sha256": hashlib.sha256(trace_bytes).hexdigest(),
    "schema_sha256": sha256(schema_path),
    "manifest_sha256": sha256(manifest_path),
    "pilots": {},
}

for model in manifest["models"]:
    if model["role"] not in {"phone-pilot", "mac-pilot"}:
        continue
    pinned = cache / model["revision"]
    for filename, expected in model["tokenizer_sha256"].items():
        assert sha256(pinned / filename) == expected
    tokenizer = Tokenizer.from_file(str(pinned / "tokenizer.json"))
    samples = {}
    for name, capture in sorted(trace.items()):
        wire = capture["wire"]
        parsed = json.loads(wire)
        validate(parsed)
        size = len(wire.encode("utf-8"))
        digits = sum("0" <= char <= "9" for char in wire)
        reserved_identity_digits = sum(char in "abcdefABCDEF" for char in
                                       parsed["id"]["runtime"] + parsed.get("token", ""))
        samples[name] = {
            "profile": parsed.get("profile"),
            "kind": parsed["kind"],
            "frame": parsed["id"]["frame"],
            "bytes": size,
            "digits": digits,
            "original_estimate": ceil(size / 3),
            "weighted_estimate": ceil((size + 2 * (digits + reserved_identity_digits)) / 3),
            "reserved_identity_digits": reserved_identity_digits,
            "tokens": len(tokenizer.encode(wire, add_special_tokens=False).ids),
            "inline_run": len(parsed.get("run", {}).get("rows", {})),
            "inline_holds": len(parsed.get("humans", {}).get("holds", [])),
            "page_rows": len(parsed.get("rows", [])) if parsed["kind"] == "page" else None,
            "wake": parsed.get("wake"),
        }
    report["pilots"][model["role"]] = {"id": model["id"], "revision": model["revision"],
                                       "tokenizer_sha256": model["tokenizer_sha256"], "samples": samples}

assert len(report["pilots"]) == 2
phone = report["pilots"]["phone-pilot"]["samples"]
mac = report["pilots"]["mac-pilot"]["samples"]
assert phone == mac
for name, case in trace.items():
    if "-after-" not in name:
        continue
    sample = phone[name]
    if sample["profile"] in {"compact", "full"}:
        assert case["wire"] == trace[name.replace("-after-", "-before-")]["wire"], name
    if sample["profile"] == "tick" and sample["kind"] == "snapshot":
        assert sample["tokens"] <= 800, name
        assert sample["weighted_estimate"] <= 800, name
for name in ("red-2023-frame-33", "sweep-04", "sweep-05", "sweep-06", "dense-holds-before"):
    before = phone[f"{name}-before-tick"]
    after = phone[f"{name}-after-tick"]
    print(f"{name:24} frame {after['frame']:3} tokens {before['tokens']:3} -> {after['tokens']:3}"
          f" | weighted {before['weighted_estimate']:3} -> {after['weighted_estimate']:3}"
          f" | inline run {before['inline_run']} -> {after['inline_run']}")
for name in sorted(phone):
    if "continuation" in name or "delta" in name:
        sample = phone[name]
        print(f"{name:42} {sample['tokens']:5} tokens, page rows {sample['page_rows']}")
print(f"Both pilots produced identical counts for {len(trace)} schema-valid wire envelopes.")
args.output.write_text(json.dumps(report, indent=2, sort_keys=True) + "\n", encoding="utf-8")
