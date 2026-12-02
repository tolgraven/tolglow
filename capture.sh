#!/usr/bin/env bash
set -euo pipefail

usage='capture.sh TOLGLOW-CHECKOUT [BEFORE-REF] [AFTER-REF]'
repo=$(cd "${1:?$usage}" && pwd)
media=$(cd "$(dirname "$0")" && pwd)
cd "$repo"
export AFTERGLOW_ROOT
AFTERGLOW_ROOT=$(cd "${AFTERGLOW_ROOT:-../afterglow}" && pwd)
test_path=test/tolglow/studio/state_stream_test.clj
before=$(git rev-parse --verify "${2:-e2fd3850167c3a1f65d58f094d48851a43c03103}^{commit}")
after=$(git rev-parse --verify "${3:-HEAD}^{commit}")
fork=$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)
git diff --exit-code "$before" "$after" -- src dev resources project.clj
git diff --exit-code "$after" -- src dev resources project.clj "$test_path"
git -C "$AFTERGLOW_ROOT" diff --exit-code "$fork" -- src resources project.clj

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
git show "$before:$test_path" > "$tmp/original-test.clj"
if [[ -n ${TOLGLOW_CLASSPATH_FILE:-} ]]; then
  classpath=$(cat "$TOLGLOW_CLASSPATH_FILE")
else
  classpath="$repo/test:$(lein classpath)"
fi
if ! java -Xms256m -Xmx768m -Djava.awt.headless=true -cp "$classpath" clojure.main \
  "$media/capture.clj" "$tmp/original-test.clj" "$repo/$test_path" > "$tmp/raw.log" 2>&1; then
  cat "$tmp/raw.log" >&2
  exit 1
fi
python3 "$media/render.py" --record "$tmp/raw.log" "$before" "$after" "$fork"
