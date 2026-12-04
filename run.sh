#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 4 ]]; then
  echo "Usage: $0 <tolglow-repo> <afterglow-repo> baseline|picker timings|capture|selector-capture" >&2
  exit 2
fi
case "$3" in baseline|picker) ;; *) exit 2 ;; esac
case "$4" in timings|capture|selector-capture) ;; *) exit 2 ;; esac

evidence=$(cd "$(dirname "$0")" && pwd -P)
tolglow=$(cd "$1" && pwd -P)
afterglow=$(cd "$2" && pwd -P)
maven=$(cd "${TOLGLOW_918_MAVEN_CACHE:?Set to the existing Maven repository}" && pwd -P)
stock=4416ca0063fae640e8730d7d3017e634a8ae5bf4
pair=8c4cb0646dbf185c70d39b3b1cd267f87eb602e9
source=src/tolglow/spatial/targets.clj
reference_blob=00c6ebe93b9b51712402f4f5fb05a12f5b534ef6
patched_blob=925972e08872c5d02c995bd9038f11c72d9bed58

umask 077
scratch=$(mktemp -d "${TMPDIR:-/tmp}/picker-1194.XXXXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
checkout="$scratch/tolglow"
export AFTERGLOW_ROOT="$scratch/afterglow"
export XDG_CACHE_HOME="$scratch/cache"
export GIT_CEILING_DIRECTORIES="$scratch"
mkdir -p "$checkout" "$AFTERGLOW_ROOT" "$XDG_CACHE_HOME"
git -C "$tolglow" archive "$stock" src/tolglow src/shared dev/tolglow test/tolglow project.clj \
  resources/gpu resources/tolglow resources/tolglow.edn resources/devices | tar -xf - -C "$checkout"
git -C "$afterglow" archive "$pair" src resources | tar -xf - -C "$AFTERGLOW_ROOT"

# The older stock harness predates fixture-role groups. Apply only the one
# change under review to keep its selector resolution identical in both arms.
cd "$checkout"
[[ $(git hash-object "$source") == "$reference_blob" ]]
if [[ "$3" == picker ]]; then
  git apply --whitespace=error --include="$source" "$evidence/picker.patch"
  [[ $(git hash-object "$source") == "$patched_blob" ]]
fi

classpath="$checkout/test:$checkout/dev:$checkout/src:$checkout/src/shared:$AFTERGLOW_ROOT/src:$checkout/resources:$AFTERGLOW_ROOT/resources"
while IFS= read -r jar; do
  [[ -r "$maven/$jar" ]] || { echo "Missing Maven dependency: $jar" >&2; exit 1; }
  classpath="$classpath:$maven/$jar"
done < "$evidence/maven-classpath.txt"

case "$4" in
  timings) args=(20 mixed background bursts) ;;
  capture) args=(2 capture) ;;
  selector-capture) args=(2 capture selector-bursts) ;;
esac
echo "Arm $3, workload $4, Tolglow $stock, Afterglow $pair, targets blob $(git hash-object "$source")" >&2
"${TOLGLOW_918_JAVA:-java}" -Djava.io.tmpdir="$XDG_CACHE_HOME" -Djava.awt.headless=true -Dclojure.main.report=stderr \
  -XX:ActiveProcessorCount=1 -Xms512m -Xmx2g -XX:+UseG1GC \
  -cp "$classpath" clojure.main -m tolglow.bench-reload-takeover "${args[@]}"
