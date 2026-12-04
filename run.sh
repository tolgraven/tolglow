#!/usr/bin/env bash
set -euo pipefail

if (( $# < 5 )); then
  echo "usage: $0 TOLGLOW_REPO TOLGLOW_SHA AFTERGLOW_REPO AFTERGLOW_SHA baseline|candidate [BASELINE_EDN [CAPTURE_DIR]]" >&2
  exit 2
fi

evidence=$(cd -- "$(dirname -- "$0")" && pwd)
tolglow_repo=$(realpath -- "$1")
afterglow_repo=$(realpath -- "$3")
export TOLGLOW_EVIDENCE_TOLGLOW_SHA TOLGLOW_EVIDENCE_AFTERGLOW_SHA
TOLGLOW_EVIDENCE_TOLGLOW_SHA=$(git -C "$tolglow_repo" rev-parse --verify "$2^{commit}")
TOLGLOW_EVIDENCE_AFTERGLOW_SHA=$(git -C "$afterglow_repo" rev-parse --verify "$4^{commit}")
variant=$5
args=("$variant")
if (( $# >= 6 )); then
  args+=("$(realpath -- "$6")")
fi
if (( $# >= 7 )); then
  mkdir -p -- "$7"
  args+=("$(realpath -- "$7")")
fi

scratch=$(mktemp -d "${TOLGLOW_EVIDENCE_TMPDIR:-/dev/shm}/tol908-installed.XXXXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
mkdir "$scratch"/{afterglow,tolglow,temp}
git -C "$afterglow_repo" archive "$TOLGLOW_EVIDENCE_AFTERGLOW_SHA" src resources project.clj |
  tar -x -C "$scratch/afterglow"
git -C "$tolglow_repo" archive "$TOLGLOW_EVIDENCE_TOLGLOW_SHA" project.clj src dev test resources docs/research/native-agent |
  tar -x -C "$scratch/tolglow"

cd "$scratch/tolglow"
export AFTERGLOW_ROOT="$scratch/afterglow" TMPDIR="$scratch/temp" XDG_CACHE_HOME="$scratch/cache"
export JAVA_TOOL_OPTIONS="-Djava.awt.headless=true -Dclojure.main.report=stderr -Djava.io.tmpdir=$TMPDIR -XX:ActiveProcessorCount=2 -XX:TieredStopAtLevel=1 -Xmx1100m ${JAVA_TOOL_OPTIONS:-}"
"${TOLGLOW_EVIDENCE_LEIN:-lein}" -o with-profile +test run -m clojure.main "$evidence/capture.clj" "${args[@]}"
