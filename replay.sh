#!/usr/bin/env bash
set -euo pipefail

# Run from the pinned Tolglow checkout after npm ci and npm run studio:build.
# Set AFTERGLOW_ROOT to the matching Afterglow checkout.
evidence=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
lane=${1:-candidate}
output=${2:?usage: replay.sh candidate|baseline OUTPUT_DIRECTORY}
case "$lane" in
  candidate) tolglow=a59256f81a5b389cc3031af38e7f86366ce4f9a2 ;;
  baseline) tolglow=57b0573c9401722ce7ccd07bff4eadece86cc22b ;;
  *) printf 'Choose candidate or baseline.\n' >&2; exit 2 ;;
esac
: "${AFTERGLOW_ROOT:?Set AFTERGLOW_ROOT to the pinned Afterglow checkout.}"
[[ $(git rev-parse HEAD) == "$tolglow" ]]
[[ $(git -C "$AFTERGLOW_ROOT" rev-parse HEAD) == 66dde0b4e195f4138329d03d5c455d1dffe2c59f ]]
[[ -s resources/studio/js/main.js && -d node_modules/playwright-core ]]
mkdir -p "$output"
control=$(mktemp -d)
owner=
cleanup() {
  if [[ -n "$owner" ]]; then
    touch "$control/stop"
    if [[ ! -s "$control/port" ]]; then kill "$owner" 2>/dev/null || true; fi
    wait "$owner" || true
  fi
  rm -rf -- "$control"
}
trap cleanup EXIT
classpath=$(lein classpath)
java -Djava.awt.headless=true -XX:ActiveProcessorCount=2 -cp "$classpath" clojure.main "$evidence/stems-onset-host.clj" "$control" > "$output/owner.log" 2>&1 &
owner=$!
for ((attempt = 0; attempt < 900; attempt++)); do
  [[ ! -s "$control/port" ]] || break
  kill -0 "$owner" || { cat "$output/owner.log" >&2; exit 1; }
  sleep 0.2
done
[[ -s "$control/port" ]] || { cat "$output/owner.log" >&2; exit 1; }
curl -fsS "http://127.0.0.1:$(cat "$control/port")/studio/js/main.js" | cmp - resources/studio/js/main.js
node "$evidence/stems-onset-browser.mjs" "$control" "$output" "$lane" | tee "$output/browser.log"
