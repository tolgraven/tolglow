#!/usr/bin/env bash
set -euo pipefail
qa=$(cd -- "$(dirname -- "$0")" && pwd)
out=${1:?Pass a fresh results directory}
mkdir -p "$out"
work=$(mktemp -d)
lein -o run -m clojure.main "$qa/live-repatch.clj" 0 "$work" > "$out/host.log" 2>&1 &
host=$!
finish() {
  touch "$work/stop"
  if [[ ! -s "$work/ready.json" ]]; then kill "$host" 2>/dev/null || true; fi
  wait "$host" || true
  rm -rf -- "$work"
}
trap finish EXIT
for ((i=0; i<120; i++)); do
  if [[ -s "$work/ready.json" ]]; then break; fi
  if ! kill -0 "$host" 2>/dev/null; then break; fi
  sleep 1
done
port=$(jq -er .port "$work/ready.json")
node "$qa/live-repatch.mjs" "http://127.0.0.1:$port" "$out/live-repatch-result.json"
