#!/usr/bin/env bash
set -euo pipefail

recipe=$(cd "$(dirname "$0")" && pwd)
receipts=${1:?Pass a result directory}
tolglow=${TOLGLOW_REPO:-/workspace/tolglow}
afterglow=${AFTERGLOW_REPO:-/workspace/afterglow}
tolglow_rev=5541b5fbabf71885fefe24d9764e7ae5c8b12764
afterglow_rev=3895916f043771ccb8765b3af5167b30acf510ee
scratch=$(mktemp -d /dev/shm/tolglow-509-position.XXXXXXXX)
trap 'rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch/tolglow" "$scratch/baseline" "$scratch/candidate" "$scratch/java" "$receipts"
receipts=$(cd "$receipts" && pwd)

git -C "$tolglow" archive "$tolglow_rev" src dev resources/tolglow.edn resources/schemas | tar -x -C "$scratch/tolglow"
git -C "$afterglow" archive "$afterglow_rev" src resources | tar -x -C "$scratch/baseline"
cp -a "$scratch/baseline/." "$scratch/candidate/"
patch -s -d "$scratch/candidate" -p1 < "$recipe/validation-only.patch"
classpath_file=${TOLGLOW_509_CLASSPATH_FILE:-/workspace/artifacts/tolglow-921-cpu-fields/benchmark.classpath}
jars=$(tr ':' '\n' < "$classpath_file" | awk '/\.jar$/' | paste -sd: -)

run_java() {
  local source=$1
  shift
  local classpath="$scratch/tolglow/src:$scratch/tolglow/src/shared:$scratch/tolglow/dev:$scratch/tolglow/resources:$scratch/$source/src:$scratch/$source/resources:$jars"
  java -XX:ActiveProcessorCount=1 -Xms384m -Xmx768m -XX:+UseG1GC -Djava.awt.headless=true \
    "-Djava.io.tmpdir=$scratch/java" -cp "$classpath" clojure.main "$recipe/compare.clj" "$@"
}

exec 8>/tmp/tolglow-dec03-owner-tests.lock
flock 8
if [[ ${TOLGLOW_509_SMOKE:-} == 1 ]]; then
  run_java baseline A1 "$receipts/A1.edn" > "$receipts/A1.log" 2>&1
  run_java candidate B1 "$receipts/B1.edn" > "$receipts/B1.log" 2>&1
  run_java baseline compare "$receipts/A1.edn" "$receipts/B1.edn" > "$receipts/summary.edn"
else
  for arm in A1 B1 B2 A2; do
    case $arm in
      A*) source=baseline ;;
      B*) source=candidate ;;
    esac
    cat /proc/loadavg > "$receipts/$arm-load-before.txt"
    run_java "$source" "$arm" "$receipts/$arm.edn" > "$receipts/$arm.log" 2>&1
    cat /proc/loadavg > "$receipts/$arm-load-after.txt"
  done
  run_java baseline compare "$receipts/A1.edn" "$receipts/B1.edn" "$receipts/B2.edn" "$receipts/A2.edn" > "$receipts/summary.edn"
fi
cat "$receipts/summary.edn"
