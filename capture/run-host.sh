#!/usr/bin/env bash
set -euo pipefail
repo=$1
control=$2
runner=$(cd "$(dirname "$0")" && pwd)
cd "$repo"
if [[ -n ${TOL967_JAR_CLASSPATH:-} ]]; then
  exec java -XX:TieredStopAtLevel=1 -Xms192m -Xmx768m -Djava.awt.headless=true -cp "$repo/resources:$repo/src:$repo/src/shared:$repo/dev:$AFTERGLOW_ROOT/src:$AFTERGLOW_ROOT/resources:$TOL967_JAR_CLASSPATH" clojure.main "$runner/host.clj" "$control"
else
  exec lein run -m clojure.main "$runner/host.clj" "$control"
fi
