#!/usr/bin/env bash
# Run from the pinned Tolglow checkout with AFTERGLOW_ROOT pointing to its paired checkout.
set -euo pipefail
harness=$(cd -- "$(dirname -- "$0")" && pwd)
out=${1:?Pass a directory for the replay receipts}
mkdir -p "$out"
control=$(mktemp -d)
cleanup() {
  touch "$control/stop"
  if [[ -n ${pid:-} ]]; then wait "$pid" || true; fi
  rm -rf -- "$control"
}
trap cleanup EXIT
npm ci
npm run studio:build
classpath=$(lein classpath)
java -Djava.awt.headless=true -cp "src:src/shared:resources:test:dev:$classpath" clojure.main \
  "$harness/tol817-1168-combined-host.clj" "$control" > "$out/owner.log" 2>&1 &
pid=$!
for ((i=0; i<600; i++)); do
  [[ ! -s "$control/port" ]] || break
  kill -0 "$pid" || { cat "$out/owner.log" >&2; exit 1; }
  sleep .2
done
test -s "$control/port"
node "$harness/tol817-1168-combined-browser.mjs" "$control" "$out"
