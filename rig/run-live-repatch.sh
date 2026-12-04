#!/usr/bin/env bash
set -euo pipefail
qa=$(cd -- "$(dirname -- "$0")" && pwd)
report=${1:-$qa}
mkdir -p "$report"
work=$(mktemp -d "${TMPDIR:-/tmp}/live-repatch.XXXXXX")
test -s resources/studio/js/main.js
lein -o run -m clojure.main "$qa/live-repatch.clj" 0 "$work" >"$report/host.log" 2>&1 &
host=$!
stop_host() {
  touch "$work/stop"
  if [[ ! -s "$work/ready.json" ]]; then kill "$host" 2>/dev/null || true; fi
  wait "$host"
}
trap 'stop_host || true' EXIT
for ((attempt=0; attempt<120; attempt++)); do
  if [[ -s "$work/ready.json" ]]; then break; fi
  if ! kill -0 "$host" 2>/dev/null; then break; fi
  sleep 2
done
if [[ ! -s "$work/ready.json" ]]; then tail -60 "$report/host.log"; exit 1; fi
browser_status=0
node "$qa/live-repatch.mjs" "http://127.0.0.1:$(jq -er .port "$work/ready.json")" "$report/live-repatch-result.json" >"$report/live-repatch.log" 2>&1 || browser_status=$?
host_status=0
stop_host || host_status=$?
trap - EXIT
printf 'browser_exit=%s\nhost_exit=%s\n' "$browser_status" "$host_status" > "$report/process-status.txt"
[[ "$browser_status" == 0 && "$host_status" == 0 ]]
