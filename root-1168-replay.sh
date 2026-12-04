#!/usr/bin/env bash
# Run from the pinned Tolglow checkout with its release built and paired Afterglow.
set -euo pipefail
evidence=$(cd "$(dirname "$0")" && pwd)
control=$(mktemp -d)
output=${1:-"$PWD/target/capture-replay"}
mkdir -p "$output"
cp=$(lein classpath)
java -Djava.awt.headless=true -cp "$cp" clojure.main "$evidence/root-1168-browser-host.clj" "$control" > "$output/owner.log" 2>&1 &
owner=$!
cleanup() { touch "$control/stop"; wait "$owner" || true; rm -r -- "$control"; }
trap cleanup EXIT
for i in {1..1200}; do [[ ! -s "$control/port" ]] || break; kill -0 "$owner" || exit 1; sleep 0.2; done
node "$evidence/root-1168-browser.mjs" "$control" "$output"
