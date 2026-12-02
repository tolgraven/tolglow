#!/usr/bin/env bash
set -euo pipefail

usage='capture.sh REPO-SOURCE-DIR TOLGLOW-REVISION before|after [RESOURCE-ROOT]'
repo=$(cd "${1:?$usage}" && pwd)
revision=${2:?$usage}
output=${3:?$usage}
resources=$(cd "${4:-$repo}" && pwd)
media_dir=$(cd "$(dirname "$0")" && pwd)
case "$output" in before|after) ;; *) printf '%s\n' "$usage" >&2 && exit 1 ;; esac

export AFTERGLOW_ROOT
AFTERGLOW_ROOT=$(cd "${AFTERGLOW_ROOT:-$(dirname "$repo")/afterglow}" && pwd)
afterglow_revision=$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)
if [[ -n ${TOLGLOW_CLASSPATH_TEMPLATE:-} ]]; then
  dependencies=$(tr ':' '\n' < "$TOLGLOW_CLASSPATH_TEMPLATE" | awk '/\.jar$/' | paste -sd ':' -)
else
  dependencies=$(cd "$repo" && lein classpath)
fi
cd "$repo"
classpath="$repo/src:$repo/src/shared:$resources/dev:$resources/dev-resources:$resources/resources:$AFTERGLOW_ROOT/src:$AFTERGLOW_ROOT/resources:$dependencies"
exec java -Xms768m -Xmx768m -Djava.awt.headless=true -cp "$classpath" clojure.main \
  "$media_dir/capture.clj" "$media_dir/$output" "$revision" "$afterglow_revision"
