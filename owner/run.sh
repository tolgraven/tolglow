#!/usr/bin/env bash
set -euo pipefail

usage='run.sh TOLGLOW_GIT_ROOT TOLGLOW_REVISION AFTERGLOW_ROOT [CLASSPATH_TEMPLATE] [baseline|candidate|overlay]'
repo=$(cd "${1:?$usage}" && pwd)
revision=$(git -C "$repo" rev-parse "${2:?$usage}^{commit}")
paired=$(cd "${3:?$usage}" && pwd)
dependencies=${4:-}
if [[ -n "$dependencies" ]]; then
  dependencies=$(realpath "$dependencies")
fi
mode=${5:-candidate}
case "$mode" in
  baseline|candidate|overlay) ;;
  *) printf '%s\n' "$usage" >&2; exit 2 ;;
esac
owner=$(cd "$(dirname "$0")" && pwd)
snapshot=$(mktemp -d "${TOL967_SNAPSHOT_PARENT:-/dev/shm}/tol967-owner.XXXXXX")
trap 'rm -rf -- "$snapshot"' EXIT
afterglow=$(git -C "$paired" rev-parse HEAD)
[[ "$afterglow" == b80b3452fd36fa34712bffc4abcf3521f6c6c5ee ]]
git -C "$repo" archive "$revision" src/tolglow src/shared resources/devices resources/gpu resources/tolglow resources/tolglow.edn project.clj dev/tolglow/build_manifest.clj | tar -xf - -C "$snapshot"
if [[ "$mode" == overlay ]]; then
  cp "$repo/src/tolglow/knobs.clj" "$snapshot/src/tolglow/knobs.clj"
  overlay_hash=$(git -C "$repo" hash-object src/tolglow/knobs.clj)
  mode=candidate
fi
cd "$snapshot"
export AFTERGLOW_ROOT="$paired"
if [[ -n "$dependencies" ]]; then
  dependencies=$(tr ':' '\n' < "$dependencies" | awk '/\.jar$/' | paste -sd ':' -)
else
  dependencies=$(lein classpath)
fi
classpath="$snapshot/src:$snapshot/src/shared:$snapshot/resources:$paired/src:$paired/resources:$dependencies"
java -XX:TieredStopAtLevel=1 -Xms96m -Xmx512m -Djava.awt.headless=true -cp "$classpath" \
  clojure.main "$owner/replay.clj" "$mode" "$revision" "$afterglow" "${overlay_hash:-}"
