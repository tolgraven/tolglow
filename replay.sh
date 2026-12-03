#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 3 ]]; then
  printf '%s\n' 'Usage: replay.sh <Tolglow checkout> <Afterglow checkout> <new results directory>' >&2
  exit 2
fi

evidence_dir=$(cd "$(dirname "$0")" && pwd)
app_dir=$(cd "$1" && pwd)
export AFTERGLOW_ROOT
AFTERGLOW_ROOT=$(cd "$2" && pwd)
mkdir -- "$3"
results_dir=$(cd "$3" && pwd)
scratch=$(mktemp -d)
server_pid=
cleanup() {
  if [[ -n "$server_pid" ]]; then
    touch "$scratch/stop"
    wait "$server_pid" || true
  fi
  rm -rf -- "$scratch"
}
trap cleanup EXIT

cd "$app_dir"
lein test tolglow.qa.audio-lfo-studio-test
classpath=$(lein classpath)
java -cp "$classpath" clojure.main "$evidence_dir/paced-probe.clj" "$results_dir/paced-probe.edn"

npm ci
npm run studio:build
port=$(python3 - <<'PY'
import socket

with socket.socket() as sock:
    sock.bind(("127.0.0.1", 0))
    print(sock.getsockname()[1])
PY
)

lein run -m tolglow.qa.audio-lfo-studio "$port" "$scratch" > "$results_dir/browser-host.log" 2>&1 &
server_pid=$!
for ((i = 0; i < 180; i++)); do
  if grep -Fq "audio-lfo-qa ready $port" "$results_dir/browser-host.log"; then
    break
  fi
  kill -0 "$server_pid"
  sleep 1
done
if ! grep -Fq "audio-lfo-qa ready $port" "$results_dir/browser-host.log"; then
  printf 'The loopback host did not become ready. See %s/browser-host.log\n' "$results_dir" >&2
  exit 1
fi

browser_status=0
browser_output="$scratch/browser/out"
CHROMIUM_PATH="$evidence_dir/chromium-linux" node dev/studio/audio-lfo-browser-qa.mjs \
  "http://127.0.0.1:$port" "$browser_output" "$scratch" || browser_status=$?
mkdir "$results_dir/browser"
for name in report.json audio-lfo-desktop.png audio-lfo-silent.png audio-lfo-phone.png; do
  if [[ -f "$browser_output/$name" ]]; then
    cp "$browser_output/$name" "$results_dir/browser/"
  fi
done
exit "$browser_status"
