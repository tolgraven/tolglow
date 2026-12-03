#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")"
stage=$(mktemp -d /tmp/tol912-difference-aot.XXXXXX)
trap 'rm -rf "$stage"' EXIT
mkdir -p "$stage"/{afterglow,tolglow/audio,candidate,classes}
git -C "${TOLGLOW_ROOT:-/workspace/tolglow}" show 25f75284:src/tolglow/audio/shape.clj > "$stage/tolglow/audio/shape.clj"
git -C "${AFTERGLOW_ROOT:-/workspace/afterglow}" show b191f62a:src/afterglow/time.clj > "$stage/afterglow/time.clj"
python3 candidate.py "$stage/tolglow/audio/shape.clj" | sed 's/^(ns tolglow.audio.shape$/(ns candidate.shape/' > "$stage/candidate/shape.clj"
jars=${LEIN_JARS:-$(tr ':' '\n' </workspace/artifacts/tolglow-921-cpu-fields/benchmark.classpath | rg '/(clojure/1.12.7|spec.alpha/0.5.238|core.specs.alpha/0.4.74)/' | paste -sd:)}
java -Xmx256m -XX:ActiveProcessorCount=2 -Dclojure.compile.path="$stage/classes" -cp "$stage:$jars" clojure.main -e "(compile 'tolglow.audio.shape) (compile 'candidate.shape)" >/dev/null
java -Xmx128m -XX:ActiveProcessorCount=2 -cp "$jars" clojure.main bytecode.clj "$stage/classes"
