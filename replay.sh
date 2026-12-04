#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 3 ]]; then
  printf 'Usage: %s TOLGLOW_GIT_CHECKOUT AFTERGLOW_GIT_CHECKOUT RECEIPT.json\n' "$0" >&2
  exit 2
fi
evidence=$(cd "$(dirname "$0")" && pwd)
tolglow=$(cd "$1" && pwd)
afterglow=$(cd "$2" && pwd)
receipt=$(realpath -m "$3")
before=82b52c801638ca70064ed24d92e23dba32c42a10
after=2c1662ff665f94d584d97c24f71dddcf16bb873e
partner=3261bae1095ad10cc54da229b08ed29c85299542
lein_bin=${TOLGLOW_LEIN_BIN:-lein}
chromium_bin=${CHROMIUM_BIN:-chromium}
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tolglow-pulse-replay.XXXXXX")
browser_pid=
cleanup() {
  if [[ -n $browser_pid ]]; then
    kill "$browser_pid" 2>/dev/null || true
    wait "$browser_pid" 2>/dev/null || true
  fi
  for attempt in {1..5}; do
    if rm -rf -- "$scratch" 2>/dev/null; then return; fi
    sleep 0.2
  done
  rm -rf -- "$scratch"
}
trap cleanup EXIT

mkdir "$scratch/afterglow" "$scratch/before" "$scratch/after"
git -C "$afterglow" archive "$partner" project.clj src resources | tar -x -C "$scratch/afterglow"
git -C "$tolglow" archive "$before" project.clj src resources dev | tar -x -C "$scratch/before"
git -C "$tolglow" archive "$after" project.clj src resources dev | tar -x -C "$scratch/after"
export AFTERGLOW_ROOT="$scratch/afterglow"
for build in before after; do
  (
    cd "$scratch/$build"
    classpath=$("$lein_bin" classpath)
    java -cp "$classpath" clojure.main "$evidence/generate-shaders.clj" "$scratch/$build-shaders.json"
    if [[ $build == after ]]; then
      java -cp "$classpath" clojure.main "$evidence/cpu-oracle.clj" "$scratch/cpu.json"
    fi
  )
done

chromium_flags=()
if [[ ${CHROMIUM_NO_SANDBOX:-0} == 1 ]]; then
  chromium_flags+=(--no-sandbox)
fi
"$chromium_bin" "${chromium_flags[@]}" --headless --no-first-run --disable-background-networking \
  --disable-dev-shm-usage --use-gl=angle --use-angle=swiftshader --enable-unsafe-swiftshader \
  --remote-debugging-port=0 --user-data-dir="$scratch/chromium" about:blank >"$scratch/browser.log" 2>&1 &
browser_pid=$!
for build in before after; do
  node "$evidence/run-browser.mjs" "$scratch/chromium" "$scratch/$build-shaders.json" \
    "$evidence/sample-webgl.js" > "$scratch/$build-webgl.json"
done

browser_version=$("$chromium_bin" --version)
python3 - "$scratch" "$receipt" "$before" "$after" "$partner" "$browser_version" <<'PY'
import json
from pathlib import Path
import sys

scratch, output, before, after, partner, browser_version = sys.argv[1:]
scratch = Path(scratch)
load = lambda name: json.loads((scratch / name).read_text())
previous, current = load("before-webgl.json"), load("after-webgl.json")
assert previous["renderer"] == current["renderer"]
assert previous["webglVersion"] == current["webglVersion"]
assert all(row["idealMatch"] for row in current["results"] if not row["devicePrecisionCase"])
receipt = {
    "tolglowBefore": before,
    "tolglowAfter": after,
    "afterglow": partner,
    "browser": browser_version.strip(),
    "renderer": current["renderer"],
    "api": current["webglVersion"],
    "cpu": load("cpu.json"),
    "before": previous["results"],
    "after": current["results"],
}
Path(output).write_text(json.dumps(receipt, indent=2) + "\n")
PY
