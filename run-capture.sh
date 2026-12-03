#!/usr/bin/env bash
set -euo pipefail
art=$(cd "$(dirname "$0")" && pwd)
repo=${TOLGLOW_GRAPH_ROOT:?Set TOLGLOW_GRAPH_ROOT to a local Tolglow repository}
paired=${AFTERGLOW_GRAPH_ROOT:?Set AFTERGLOW_GRAPH_ROOT to a local Afterglow repository}
product=${TOLGLOW_CAPTURE_REF:?Set TOLGLOW_CAPTURE_REF to the XR8 commit}
afterglow=b191f62a1a4f48bf97af9c85d461fa2254aa32e6
lein=${TOLGLOW_LEIN:-lein}
work=$(mktemp -d "${TOLGLOW_CAPTURE_TMPDIR:-${TMPDIR:-/tmp}}/tolglow-884-xr8.XXXXXX")
trap 'rm -rf -- "$work"' EXIT
export AFTERGLOW_ROOT="$work/afterglow" TMPDIR="$work/tmp" XDG_CACHE_HOME="$work/cache"
export JAVA_TOOL_OPTIONS="-XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 -Xmx750m -Djava.io.tmpdir=$TMPDIR"
mkdir -p "$work/tolglow" "$AFTERGLOW_ROOT" "$TMPDIR" "$XDG_CACHE_HOME"
git -C "$repo" archive "$product" src resources dev test docs/effect-recipes.md project.clj | tar -xf - -C "$work/tolglow"
git -C "$paired" archive "$afterglow" src resources project.clj | tar -xf - -C "$AFTERGLOW_ROOT"
cd "$work/tolglow"
printf 'Tolglow %s · Afterglow %s\n' "$product" "$afterglow"
flock /tmp/tolglow-dec03-owner-tests.lock "$lein" -o run -m clojure.main "$art/capture.clj" "$art"
gzip -n -f "$art/packets.edn"
