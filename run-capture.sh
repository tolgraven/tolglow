#!/usr/bin/env bash
set -euo pipefail
art=$(cd "$(dirname "$0")" && pwd)
repo=${TOLGLOW_GRAPH_ROOT:?Set TOLGLOW_GRAPH_ROOT to the review checkout}
paired=${AFTERGLOW_GRAPH_ROOT:?Set AFTERGLOW_GRAPH_ROOT to a local Afterglow repository}
ref=${TOLGLOW_GUARD_REF:-HEAD}
lein=${TOLGLOW_LEIN:-lein}
afterglow=b191f62a1a4f48bf97af9c85d461fa2254aa32e6
scratch=${TOLGLOW_CAPTURE_TMPDIR:-${TMPDIR:-/tmp}}
if [[ -z ${TOLGLOW_CAPTURE_TMPDIR:-} && -d /dev/shm && -w /dev/shm ]]; then
  scratch=/dev/shm
fi
work=$(mktemp -d "$scratch/tolglow-836-capture.XXXXXX")
trap 'rm -rf -- "$work"' EXIT
export AFTERGLOW_ROOT="$work/afterglow" TMPDIR="$work/tmp" XDG_CACHE_HOME="$work/cache"
export JAVA_TOOL_OPTIONS="-XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 -Xmx750m -Djava.io.tmpdir=$TMPDIR"
mkdir -p "$work/tolglow" "$AFTERGLOW_ROOT" "$TMPDIR" "$XDG_CACHE_HOME"
git -C "$repo" archive "$ref" src resources dev test docs/effect-recipes.md project.clj | tar -xf - -C "$work/tolglow"
git -C "$paired" archive "$afterglow" src resources project.clj | tar -xf - -C "$AFTERGLOW_ROOT"
cd "$work/tolglow"
printf 'Tolglow %s · Afterglow %s\n' "$(git -C "$repo" rev-parse "$ref")" "$afterglow"
if [[ ${1:-} == --review ]]; then
  "$lein" -o run -m clojure.main "$art/review-capture.clj" "${2:-$art/review-rows.csv}"
else
  "$lein" -o run -m clojure.main "$art/replay.clj" "$art/mapped-input.edn" "$art/ported-packet-rows.edn"
fi
