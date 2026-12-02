#!/usr/bin/env bash
set -euo pipefail

usage='capture.sh TOLGLOW-CHECKOUT'
repo=$(cd "${1:?$usage}" && pwd)
media=$(cd "$(dirname "$0")" && pwd)
export AFTERGLOW_ROOT
AFTERGLOW_ROOT=$(cd "${AFTERGLOW_ROOT:-$(dirname "$repo")/afterglow}" && pwd)
revision=$(git -C "$repo" rev-parse HEAD)
afterglow_revision=$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)
runtime_blob=$(git -C "$repo" rev-parse HEAD:src/tolglow/studio/query_stream.clj)
git -C "$repo" diff --exit-code HEAD -- src/tolglow/studio/query_stream.clj
if [[ -n ${TOLGLOW_CLASSPATH_TEMPLATE:-} ]]; then
  dependencies=$(tr ':' '\n' < "$TOLGLOW_CLASSPATH_TEMPLATE" | awk '/\.jar$/' | paste -sd ':' -)
else
  dependencies=$(cd "$repo" && lein classpath)
fi
cd "$repo"
classpath="$repo/src:$repo/src/shared:$repo/resources:$AFTERGLOW_ROOT/src:$AFTERGLOW_ROOT/resources:$dependencies"
exec java -Xms256m -Xmx768m -Djava.awt.headless=true -cp "$classpath" clojure.main \
  "$media/capture.clj" "$revision" "$runtime_blob" "$afterglow_revision" "$media/retirement-trace.json"
