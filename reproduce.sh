#!/usr/bin/env bash
set -euo pipefail
# Usage: bash reproduce.sh /path/to/tolglow
proof=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
repo=${1:?Tolglow checkout required}
base=1e37b88ebd8b133999e8fafc0b5483ef66c4d7d8
candidate=5e4982c24ebc05e73b57b0ff1086d0b498288c4c
scratch=$(mktemp -d)
trap 'rm -rf -- "$scratch"' EXIT
for phase in before after; do
  revision=$base
  expect=baseline
  if [ "$phase" = after ]; then revision=$candidate; expect=fixed; fi
  checkout="$scratch/$phase"
  mkdir -p "$checkout"
  git -C "$repo" archive "$revision" resources/devices/ableton-live test/js/ableton-live | tar -xf - -C "$checkout"
  node "$proof/capture.cjs" "$checkout" "$proof/cue-page.json" "$expect" "$revision" > "$proof/$phase.json"
done
if [ "${EVIDENCE_CAPTURE_ONLY:-0}" != 1 ]; then
  python3 "$proof/render.py"
fi
