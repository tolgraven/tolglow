#!/usr/bin/env bash
set -euo pipefail

origin_port=$1
controls=$2
output=$3
evidence=$(cd -- "$(dirname -- "$0")" && pwd)
mkdir -p "$controls" "$output"
if [[ -e "$controls/ready.json" || -e "$controls/stop" ]]; then
  printf '%s\n' 'Use a fresh controls directory.' >&2
  exit 2
fi

lein -o run -m clojure.main "${TOLGLOW_QA_HOST_SCRIPT:-$evidence/loopback-show.clj}" "$origin_port" "$controls" > "$output/host.log" 2>&1 &
host_pid=$!
finish_host() {
  : > "$controls/stop"
  if [[ ! -s "$controls/ready.json" ]] && kill -0 "$host_pid" 2>/dev/null; then
    kill "$host_pid" 2>/dev/null || true
  fi
  local status=0
  wait "$host_pid" || status=$?
  printf 'host_exit=%s\n' "$status" >> "$output/process-status.txt"
  return "$status"
}
trap 'finish_host || true' EXIT

for ((attempt=0; attempt<120; attempt++)); do
  if [[ -s "$controls/ready.json" ]]; then
    break
  fi
  if ! kill -0 "$host_pid" 2>/dev/null; then
    break
  fi
  sleep 2
done
if [[ ! -s "$controls/ready.json" ]]; then
  printf '%s\n' 'Capture host did not become ready.' >&2
  exit 1
fi

browser_status=0
node "$evidence/browser.mjs" "http://127.0.0.1:$(jq -er .port "$controls/ready.json")" "$controls" "$output" "${TOL_ROOM_EXPECTED:?}" > "$output/browser-checks.log" 2>&1 || browser_status=$?
printf 'browser_exit=%s\n' "$browser_status" >> "$output/process-status.txt"

host_status=0
finish_host || host_status=$?
trap - EXIT

if [[ "$browser_status" != 0 || "$host_status" != 0 ]]; then
  exit 1
fi
jq -e '.result == "pass"' "$output/browser-report.json" >/dev/null
printf '%s\n' 'wrapper_exit=0' >> "$output/process-status.txt"
