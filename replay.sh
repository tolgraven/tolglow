#!/usr/bin/env bash
set -euo pipefail

check_only=false
if [[ ${1:-} == --check ]]; then
  check_only=true
  shift
fi
if [[ $# != 3 ]]; then
  printf 'Usage: %s [--check] TOLGLOW_CHECKOUT AFTERGLOW_CHECKOUT OUTPUT_DIRECTORY\n' "$0" >&2
  exit 2
fi

absolute_directory() {
  (CDPATH='' cd -- "$1" && pwd -P)
}

verify_revision() {
  local checkout=$1 expected=$2 project=$3 actual
  actual=$(git -C "$checkout" rev-parse --verify HEAD)
  if [[ "$actual" != "$expected" ]]; then
    printf '%s checkout is at %s. This replay was captured at %s.\n' "$project" "$actual" "$expected" >&2
    return 1
  fi
}

evidence=$(absolute_directory "$(dirname "$0")")
tolglow=$(absolute_directory "$1")
export AFTERGLOW_ROOT
AFTERGLOW_ROOT=$(absolute_directory "$2")
verify_revision "$tolglow" 904c9649d69272580980c4460f2afe5b583e7a5d Tolglow
verify_revision "$AFTERGLOW_ROOT" 3895916f043771ccb8765b3af5167b30acf510ee Afterglow
if [[ ! -f "$tolglow/project.clj" || ! -f "$tolglow/dev/tolglow/perf/led_lod.clj" ||
      ! -f "$AFTERGLOW_ROOT/project.clj" || ! -f "$AFTERGLOW_ROOT/src/afterglow/render/ir.clj" ]]; then
  printf 'Both checkouts must include the project manifests and the benchmark source.\n' >&2
  exit 2
fi

if [[ "$check_only" == true ]]; then
  "${JAVA_CMD:-${JAVA_HOME:+$JAVA_HOME/bin/}java}" -version
  (cd "$tolglow" && lein version)
  printf 'Verified both replay revisions and the Java and Leiningen launchers.\n'
  exit 0
fi

mkdir -p -- "$3"
output=$(absolute_directory "$3")
export JAVA_TOOL_OPTIONS="${JAVA_TOOL_OPTIONS:+$JAVA_TOOL_OPTIONS }-XX:ActiveProcessorCount=2"
cd "$tolglow"
lein with-profile +benchmark run -m tolglow.perf.led-lod \
  --scope stages --show tolglow.showcase/model --timeline tolglow.showcase/play! \
  --output "$output/showcase-stages.edn"
lein with-profile +benchmark run -m clojure.main \
  "$evidence/capture.clj" "$output/mixed-capture.edn"
