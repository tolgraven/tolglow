#!/usr/bin/env bash
set -euo pipefail
output=$(realpath -m "${1:?output directory}")
repro=$(cd "$(dirname "$0")" && pwd)

# Run from the Tolglow source checkout, with the paired Afterglow checkout next to it.
npm ci
npm run studio:test
npm run studio:build
classpath=$(lein classpath)
scratch=$(mktemp -d)
mkdir -p "$output" "$scratch"/{state,cache}
export XDG_STATE_HOME="$scratch/state" XDG_CACHE_HOME="$scratch/cache"
export TOL883_DEMO_LABELS=0 TOL883_COMPACT_RIG=1
cleanup() {
  touch "$scratch/stop"
  if [[ -v server ]]; then wait "$server" || true; fi
  rm -rf -- "$scratch"
}
trap cleanup EXIT
cp "$repro/browser.mjs" "$scratch/browser.mjs"
ln -s "$PWD/node_modules" "$scratch/node_modules"
java -Djava.awt.headless=true -cp "$classpath" clojure.main "$repro/host.clj" "$scratch" > "$output/owner.log" 2>&1 &
server=$!
for ((i = 0; i < 160; i++)); do
  [[ ! -s "$scratch/ready" ]] || break
  kill -0 "$server" || { cat "$output/owner.log"; exit 1; }
  sleep 1
done
origin="http://127.0.0.1:$(cat "$scratch/ready")"
curl -fsS "$origin/studio/js/main.js" | cmp - resources/studio/js/main.js
node "$scratch/browser.mjs" "$origin" "$scratch" > "$output/acceptance.json"
touch "$scratch/stop"
wait "$server"
unset server
python "$repro/media.py" "$scratch" "$output"
cp "$scratch/expected-spans.json" "$output/spans.json"
