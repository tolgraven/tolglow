#!/usr/bin/env bash
set -euo pipefail
if (( $# < 2 || $# > 3 )); then
  printf 'Usage: bash %s TOLGLOW_REPO AFTERGLOW_REPO [OUTPUT_JSON]\n' "$0" >&2
  exit 2
fi
artifact_dir=$(cd -- "$(dirname -- "$0")" && pwd)
tolglow_repo=$(cd -- "$1" && pwd)
afterglow_repo=$(cd -- "$2" && pwd)
output=${3:-"$artifact_dir/capture.json"}
classpath_file=${TOLGLOW_JVM_CLASSPATH:-}
if [[ $output != /* ]]; then output="$PWD/$output"; fi
if [[ -n $classpath_file && $classpath_file != /* ]]; then classpath_file="$PWD/$classpath_file"; fi
tolglow=$(git -C "$tolglow_repo" rev-parse "${TOLGLOW_REVISION:-9bbd80749bde3b0dec2f04cbfd94f1df380ecbc3}^{commit}")
afterglow=$(git -C "$afterglow_repo" rev-parse "${AFTERGLOW_REVISION:-dde534b4618eab0747e04ef53177df9b087c9127}^{commit}")
snapshot=$(mktemp -d "${TMPDIR:-/tmp}/retarget-831-knob.XXXXXX")
trap 'rm -rf -- "$snapshot"' EXIT
mkdir -p "$snapshot"/{tol,ag,jtmp}
git -C "$tolglow_repo" archive "$tolglow" project.clj dev/tolglow/build_manifest.clj src test resources | tar -x -C "$snapshot/tol"
git -C "$afterglow_repo" archive "$afterglow" project.clj src resources | tar -x -C "$snapshot/ag"
cd "$snapshot/tol"
if [[ -z $classpath_file ]]; then
  classpath_file="$snapshot/classpath.txt"
  AFTERGLOW_ROOT="$snapshot/ag" lein classpath > "$classpath_file"
fi
jars=$(tr ':' '\n' < "$classpath_file" | awk '/[.]jar$/ { printf "%s:", $0 }')
if [[ -z $jars ]]; then
  printf 'No dependency jars found in %s\n' "$classpath_file" >&2
  exit 1
fi
java -XX:+UseSerialGC -XX:ActiveProcessorCount=1 -XX:TieredStopAtLevel=1 -Xmx540m \
  -Djava.awt.headless=true -Djava.io.tmpdir="$snapshot/jtmp" \
  -cp "src:src/shared:resources:test:$snapshot/ag/src:$snapshot/ag/resources:$jars" \
  clojure.main "$artifact_dir/capture.clj" "$output" "$tolglow" "$afterglow"
