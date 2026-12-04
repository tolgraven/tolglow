#!/usr/bin/env bash
set -euo pipefail

evidence=$(cd -- "$(dirname -- "$0")" && pwd)
tolglow_repo=${1:?Set reference Tolglow checkout}
afterglow_repo=${2:?Set reference Afterglow checkout}
maven_root=${TOLGLOW_918_MAVEN_CACHE:?Set Maven cache path}
workload=${3:-replay}
case "$workload" in
  replay|stock-bursts|candidate-bursts) ;;
  *) printf 'Unknown workload %s\n' "$workload" >&2; exit 2 ;;
esac
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tolglow-918-receipts.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT

tolglow=4416ca0063fae640e8730d7d3017e634a8ae5bf4
afterglow=8c4cb0646dbf185c70d39b3b1cd267f87eb602e9
printf 'Tolglow %s\nAfterglow %s\n' "$tolglow" "$afterglow"
export AFTERGLOW_ROOT="$scratch/afterglow"
export XDG_CACHE_HOME="$scratch/cache"
checkout="$scratch/tolglow"
mkdir -p "$AFTERGLOW_ROOT" "$XDG_CACHE_HOME" "$checkout"
git -C "$afterglow_repo" archive "$afterglow" src resources | tar -xf - -C "$AFTERGLOW_ROOT"
git -C "$tolglow_repo" archive "$tolglow" src/tolglow src/shared project.clj dev/tolglow test/tolglow \
  resources/gpu resources/tolglow resources/tolglow.edn resources/devices | tar -xf - -C "$checkout"

jars=()
while IFS= read -r jar; do
  [[ -f "$maven_root/$jar" ]] || { printf 'Missing Maven dependency %s\n' "$jar" >&2; exit 1; }
  jars+=("$maven_root/$jar")
done < "$evidence/maven-classpath.txt"
jar_classpath=$(IFS=:; printf '%s' "${jars[*]}")
classpath="$checkout/test:$checkout/dev:$checkout/src:$checkout/src/shared:$AFTERGLOW_ROOT/src:$checkout/resources:$AFTERGLOW_ROOT/resources:$jar_classpath"
cd "$checkout"
quantization="$AFTERGLOW_ROOT/src/afterglow/control/quantization.clj"
cmp "$quantization" "$evidence/quantization-stock.clj"
command=("$evidence/replay.clj")
case "$workload" in
  stock-bursts)
    command=(-m tolglow.bench-reload-takeover 20 mixed background bursts)
    ;;
  candidate-bursts)
    cp "$evidence/quantization-candidate.clj" "$quantization"
    command=(-m tolglow.bench-reload-takeover 20 mixed background bursts)
    ;;
esac
printf 'Workload %s\n' "$workload"
"${TOLGLOW_918_JAVA:-java}" -Djava.io.tmpdir="$XDG_CACHE_HOME" -Djava.awt.headless=true \
  -XX:ActiveProcessorCount=1 -Xms512m -Xmx2g -XX:+UseG1GC -cp "$classpath" clojure.main "${command[@]}"
