#!/usr/bin/env bash
set -euo pipefail
artifact="$(cd "$(dirname "$0")" && pwd)"
tolglow_rev=906e5eb0b26084516f75ec7b78ebbac9513901fe
afterglow_rev=6545eb4569af7c72910a4476627d8614b8c4ba4b
scratch="$(mktemp -d /dev/shm/tolglow-387-ordinary.XXXXXX)"
trap 'rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch"/{tolglow,afterglow,java-tmp,lein,cache,state}
git -C "${TOLGLOW_REPO:-/workspace/tolglow}" archive "$tolglow_rev" project.clj src dev resources | tar -xf - -C "$scratch/tolglow"
git -C "${AFTERGLOW_REPO:-/workspace/afterglow}" archive "$afterglow_rev" project.clj src dev resources | tar -xf - -C "$scratch/afterglow"
export AFTERGLOW_ROOT="$scratch/afterglow" XDG_CACHE_HOME="$scratch/cache" XDG_STATE_HOME="$scratch/state"
cd "$scratch/tolglow"
classpath=""
if [[ -n "${TOLGLOW_BENCHMARK_CLASSPATH:-}" ]]; then
  jars="$(tr ':' '\n' <"$TOLGLOW_BENCHMARK_CLASSPATH" | awk '/[.]jar$/' | paste -sd: -)"
  classpath="src:src/shared:dev:resources:$AFTERGLOW_ROOT/src:$AFTERGLOW_ROOT/dev:$AFTERGLOW_ROOT/resources:$jars"
else
  classpath="$("${LEIN:-lein}" -o with-profile +benchmark classpath)"
fi
jvm=()
if [[ "${PROBE_JIT_MODE:-}" == c1 ]]; then
  jvm+=(-XX:TieredStopAtLevel=1)
fi
if [[ -n "${CLASSIFICATION_TEST_DIR:-}" ]]; then
  classpath="$CLASSIFICATION_TEST_DIR/test:$classpath"
fi
arguments=()
reports=()
while (( $# )); do
  label="$1"
  mode="$4"
  name="$label-$mode"
  reports+=("$name")
  arguments+=("$1" "$2" "$3" "$4" "$scratch/$name.edn")
  shift 4
done
status=0
flock -w 420 "${PROBE_LOCK:-/tmp/tolglow-dec03-owner-tests.lock}" \
  nice -n 10 java "${jvm[@]}" -XX:ActiveProcessorCount=2 -Xmx768m -XX:+UseSerialGC -Djava.awt.headless=true \
  "-Djava.io.tmpdir=$scratch/java-tmp" -cp "$classpath" clojure.main "${CAPTURE_SCRIPT:-$artifact/capture.clj}" "${arguments[@]}" || status=$?
for name in "${reports[@]}"; do
  if [[ -f "$scratch/$name.edn" ]]; then
    gzip -n -c "$scratch/$name.edn" > "$artifact/$name.edn.gz"
  fi
done
if (( status )); then
  find "$scratch/java-tmp" -maxdepth 1 -name 'clojure-*.edn' -exec cat {} +
fi
exit "$status"
