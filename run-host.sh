#!/usr/bin/env bash
set -euo pipefail
repo=$1
shift
runner=$(cd "$(dirname "$0")" && pwd)
cd "$repo"
if [[ -n ${TOL958_JAR_CLASSPATH:-} ]]; then
  exec java -XX:TieredStopAtLevel=1 -Xms192m -Xmx768m -Djava.awt.headless=true -cp "${TOL958_ASSETS:-$repo/resources}:$repo/resources:${TOL958_SOURCE:-$repo/src}:$repo/src:$repo/src/shared:$repo/dev:$AFTERGLOW_ROOT/src:$AFTERGLOW_ROOT/resources:$TOL958_JAR_CLASSPATH" clojure.main "$runner/studio-capture.clj" "$@"
else
  exec "${TOL958_LEIN:-lein}" run -m clojure.main "$runner/studio-capture.clj" "$@"
fi
