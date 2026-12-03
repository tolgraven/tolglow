#!/usr/bin/env bash
set -euo pipefail
art=$(cd "$(dirname "$0")" && pwd)
repo=${TOLGLOW_GRAPH_ROOT:?Set TOLGLOW_GRAPH_ROOT to a local Tolglow repository}
afterglow=${AFTERGLOW_GRAPH_ROOT:?Set AFTERGLOW_GRAPH_ROOT to a local Afterglow repository}
lein=${TOLGLOW_LEIN:-lein}
scratch=${TOLGLOW_CAPTURE_TMPDIR:-${TMPDIR:-/tmp}}
if [[ -z ${TOLGLOW_CAPTURE_TMPDIR:-} && -d /dev/shm && -w /dev/shm ]]; then
  scratch=/dev/shm
fi
work=$(mktemp -d "$scratch/tolglow-884-flash.XXXXXX")
trap 'rm -rf -- "$work"' EXIT
export TMPDIR="$work/tmp" XDG_CACHE_HOME="$work/cache"
export JAVA_TOOL_OPTIONS="-XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 -Xmx750m -Djava.io.tmpdir=$TMPDIR"
mkdir -p "$TMPDIR" "$XDG_CACHE_HOME"

run() {
  local arm=$1 product=$2 paired=$3
  local folder="$work/$arm"
  export AFTERGLOW_ROOT="$folder/afterglow"
  mkdir -p "$folder/tolglow" "$AFTERGLOW_ROOT"
  git -C "$repo" archive "$product" src resources dev test docs/effect-recipes.md project.clj | tar -xf - -C "$folder/tolglow"
  git -C "$afterglow" archive "$paired" src resources project.clj | tar -xf - -C "$AFTERGLOW_ROOT"
  (cd "$folder/tolglow"
   printf 'Tolglow %s · Afterglow %s\n' "$product" "$paired"
   "$lein" -o run -m clojure.main "$art/probe.clj" "$arm" "$art/mapped-input.edn" "$art/$arm-packet-rows.edn")
  rm -rf -- "$folder"
}

run master 4c99f6e94e52e42f12c8c833dc4b9559b20469eb b191f62a1a4f48bf97af9c85d461fa2254aa32e6
run archive c506fb6a873a9324fb58435caea46eb7df952480 c1e1e216f964eb74882ae6bc77d393f8455c13a9
