#!/usr/bin/env bash
set -euo pipefail
# Run at the candidate Tolglow checkout with its pinned Afterglow checkout set in AFTERGLOW_ROOT.
evidence=$(cd "${1:?Directory containing replay.clj, studio.mjs and animate.py}" && pwd)
output=${2:-"$evidence"}
mkdir -p "$output"
output=$(cd "$output" && pwd)
control=$(mktemp -d)
script=$(mktemp .studio-holds-854.XXXXXX.mjs)
cleanup(){
  if [[ -n "${pid:-}" ]]; then
    touch "$control/stop"
    wait "$pid" || true
  fi
  rm -rf -- "$control" "$script"
}
trap cleanup EXIT
export CAPTURE_TOLGLOW=$(git rev-parse HEAD)
export CAPTURE_AFTERGLOW=$(git -C "${AFTERGLOW_ROOT:?Set the paired Afterglow checkout}" rev-parse HEAD)
export XDG_CACHE_HOME="$control/cache" XDG_STATE_HOME="$control/state" XDG_CONFIG_HOME="$control/config"
npm ci
npm run studio:build
sha256sum resources/studio/js/main.js resources/studio/compute/runtime/transport.js > "$output/studio-assets.sha256"
classpath=$(lein classpath)
java -Djava.awt.headless=true -cp "$classpath" clojure.main "$evidence/replay.clj" "$control" "$output" > "$output/owner.log" 2>&1 &
pid=$!
for ((attempt=0; attempt<600; attempt+=1)); do
  [[ ! -s "$control/port" ]] || break
  kill -0 "$pid" || exit 1
  sleep .25
done
cp "$evidence/studio.mjs" "$script"
node "$script" "$control" "$output"
wait "$pid"
python3 "$evidence/animate.py" "$output"
