#!/usr/bin/env bash
set -euo pipefail

recipe=$(cd "$(dirname "$0")" && pwd)
tolglow=${TOLGLOW_REPO:-/workspace/tolglow}
afterglow=${AFTERGLOW_REPO:-/workspace/afterglow}
tolglow_rev=5541b5fbabf71885fefe24d9764e7ae5c8b12764
afterglow_rev=3895916f043771ccb8765b3af5167b30acf510ee
scratch=$(mktemp -d /dev/shm/tolglow-509-replay.XXXXXXXX)
trap 'rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch/tolglow" "$scratch/afterglow" "$scratch/java"

git -C "$tolglow" archive "$tolglow_rev" src dev resources/tolglow.edn resources/schemas | tar -x -C "$scratch/tolglow"
git -C "$afterglow" archive "$afterglow_rev" src dev resources | tar -x -C "$scratch/afterglow"

classpath_file=${TOLGLOW_509_CLASSPATH_FILE:-/workspace/artifacts/tolglow-921-cpu-fields/benchmark.classpath}
jars=$(tr ':' '\n' < "$classpath_file" | awk '/\.jar$/' | paste -sd: -)
export AFTERGLOW_ROOT="$scratch/afterglow"
classpath="$scratch/tolglow/src:$scratch/tolglow/src/shared:$scratch/tolglow/dev:$scratch/tolglow/resources:$scratch/afterglow/src:$scratch/afterglow/dev:$scratch/afterglow/resources:$jars"
cd "$scratch/tolglow"

case ${1:-audit} in
  audit)
    java -XX:ActiveProcessorCount=1 -XX:TieredStopAtLevel=1 -Xms384m -Xmx1024m -XX:+UseG1GC -Djava.awt.headless=true \
      "-Djava.io.tmpdir=$scratch/java" -cp "$classpath" clojure.main "$recipe/audit.clj"
    ;;
  frame|showcase|all)
    flock /tmp/tolglow-dec03-owner-tests.lock \
      java -XX:ActiveProcessorCount=2 -Xms384m -Xmx1024m -XX:+UseG1GC -Djava.awt.headless=true \
      "-Djava.io.tmpdir=$scratch/java" -cp "$classpath" clojure.main "$recipe/replay.clj" "$1"
    ;;
  *) printf 'Use audit, frame, showcase, or all.\n' >&2; exit 2 ;;
esac
