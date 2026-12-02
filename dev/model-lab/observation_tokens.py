#!/usr/bin/env python3
"""Verify the model-lab pins and count exact observation wire JSON for #849."""

import argparse
import hashlib
import json
from pathlib import Path

from jsonschema import Draft202012Validator
from tokenizers import Tokenizer, __version__

from prepare import PILOTS, tokenizer_files


def digest(data):
    return hashlib.sha256(data).hexdigest()


def size(text, tokenizer):
    data = text.encode("utf-8")
    return {
        "bytes": len(data),
        "sha256": digest(data),
        "estimate": (len(data) + 2) // 3,
        "tokens": len(tokenizer.encode(text, add_special_tokens=False).ids),
    }


def fit(text, cap, tokenizer):
    result = size(text, tokenizer)
    return {
        **result,
        "cap": cap,
        "fits": result["tokens"] <= cap if cap is not None else None,
    }


def measure(trace, validator, tokenizer):
    rows = {}
    for name, case in trace.items():
        wire = json.loads(case["wire"])
        validator.validate(wire)
        rows[name] = {
            "kind": wire["kind"],
            "profile": wire.get("profile"),
            "frame": wire["id"]["frame"],
            "wake": wire.get("wake"),
            "observation_digest": wire["digest"],
            "wire": fit(case["wire"], case["cap"], tokenizer),
            "sections": {
                section: fit(value["text"], value["budget"], tokenizer)
                for section, value in case["sections"].items()
            },
            "changes": {
                section: size(text, tokenizer)
                for section, text in (case["changes"] or {}).items()
            },
            "rows": size(case["rows"], tokenizer) if case["rows"] is not None else None,
        }
    return rows


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("trace", type=Path)
    parser.add_argument("schema", type=Path)
    parser.add_argument("tokenizer_cache", type=Path)
    parser.add_argument("--manifest", type=Path, default=Path(__file__).with_name("models.json"))
    args = parser.parse_args()
    if __version__ != "0.22.2":
        parser.error("model lab pins tokenizers==0.22.2")

    trace_bytes = args.trace.read_bytes()
    schema_bytes = args.schema.read_bytes()
    manifest_bytes = args.manifest.read_bytes()
    trace = json.loads(trace_bytes)
    schema = json.loads(schema_bytes)
    Draft202012Validator.check_schema(schema)
    validator = Draft202012Validator(schema)
    models = {model["role"]: model for model in json.loads(manifest_bytes)["models"]}
    report = {
        "tokenizers": __version__,
        "trace_sha256": digest(trace_bytes),
        "schema_sha256": digest(schema_bytes),
        "manifest_sha256": digest(manifest_bytes),
        "pilots": {},
    }

    for role in PILOTS:
        model = models[role]
        directory = tokenizer_files(model, args.tokenizer_cache)
        tokenizer = Tokenizer.from_file(str(directory / "tokenizer.json"))
        report["pilots"][role] = {
            "id": model["id"],
            "revision": model["revision"],
            "verified_sha256": model["tokenizer_sha256"],
            "samples": measure(trace, validator, tokenizer),
        }

    print(json.dumps(report, indent=2, sort_keys=True))


if __name__ == "__main__":
    main()
