#!/usr/bin/env bash
set -euo pipefail

source_dir=$(realpath "${1:?pass the verified Tolglow checkout}")
export AFTERGLOW_ROOT=$(realpath "${2:?pass the CI-pinned Afterglow checkout}")
output_dir=$(realpath -m "${3:?pass an output directory}")
evidence_dir=$(cd "$(dirname "$0")" && pwd)
export TOLGLOW_TIMELINE_REVISION=$(git -C "$source_dir" rev-parse HEAD)
export TOLGLOW_TIMELINE_AFTERGLOW=$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)
export NODE_PATH="$source_dir/node_modules"

[[ "$TOLGLOW_TIMELINE_REVISION" == eb50bc073f453110b7874041202bea1e79dd096b ]]
[[ "$TOLGLOW_TIMELINE_AFTERGLOW" == b191f62a1a4f48bf97af9c85d461fa2254aa32e6 ]]
mkdir -p "$output_dir"
scratch=$(mktemp -d)
owner_pid=''
cleanup() {
  if [[ -n "$owner_pid" ]]; then
    kill "$owner_pid" 2>/dev/null || true
    wait "$owner_pid" 2>/dev/null || true
  fi
  rm -rf -- "$scratch"
}
trap cleanup EXIT

cd "$source_dir"
lein classpath "$scratch/classpath"
bundle=$(sha256sum resources/studio/js/main.js | cut -d ' ' -f1)
ready="$scratch/ready.json"
java -Djava.awt.headless=true -cp "$(cat "$scratch/classpath")" clojure.main "$evidence_dir/video-owner.clj" \
  "$scratch/recovery" "$ready" "$scratch/opens" > "$output_dir/video-owner.log" 2>&1 &
owner_pid=$!
for ((i = 0; i < 150; i++)); do
  [[ ! -s "$ready" ]] || break
  kill -0 "$owner_pid" || break
  sleep 1
done
if [[ ! -s "$ready" ]]; then
  cat "$output_dir/video-owner.log"
  exit 1
fi
node "$evidence_dir/video-browser.cjs" "$ready" "$output_dir" "$bundle" "$scratch/opens"
