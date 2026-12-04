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
  if [[ "$actual" != "$expected" ]] ||
     [[ -n $(git -C "$checkout" status --porcelain --untracked-files=no) ]]; then
    printf '%s requires the clean revision %s. Found %s.\n' "$project" "$expected" "$actual" >&2
    return 1
  fi
}

evidence=$(absolute_directory "$(dirname "$0")")
tolglow=$(absolute_directory "$1")
export AFTERGLOW_ROOT
AFTERGLOW_ROOT=$(absolute_directory "$2")
verify_revision "$tolglow" 904c9649d69272580980c4460f2afe5b583e7a5d Tolglow
verify_revision "$AFTERGLOW_ROOT" 3895916f043771ccb8765b3af5167b30acf510ee Afterglow
java=${JAVA_CMD:-${JAVA_HOME:+$JAVA_HOME/bin/}java}
"$java" -version
(cd "$tolglow" && lein version)
if [[ "$check_only" == true ]]; then
  exit 0
fi

mkdir -p -- "$3"
output=$(absolute_directory "$3")
cd "$tolglow"
classpath=$(lein with-profile +benchmark classpath)
for trial in control-a stages-b stages-c control-d; do
  mode=${trial%-*}
  "$java" -Dfile.encoding=UTF-8 -Djava.awt.headless=true -Dtolglow.version=0.2.0-SNAPSHOT \
    -XX:ActiveProcessorCount=2 -Xms768m -Xmx768m -cp "$classpath" \
    clojure.main "$evidence/capture.clj" "$mode" "$output/$trial.edn"
done
mkdir -p "$output/compile-forward" "$output/compile-reverse"
for direction in forward reverse; do
  mode=inline
  if [[ "$direction" == reverse ]]; then
    mode=prewarmed
  fi
  "$java" -Dfile.encoding=UTF-8 -Djava.awt.headless=true -Dtolglow.version=0.2.0-SNAPSHOT \
    -XX:ActiveProcessorCount=2 -XX:+UnlockExperimentalVMOptions -XX:-UseFastUnorderedTimeStamps \
    -Xms768m -Xmx768m -cp "$classpath" clojure.main "$evidence/compile_probe.clj" \
    "$evidence/capture.clj" "$mode" "$output/compile-$direction"
done
"$java" -cp "$classpath" clojure.main "$evidence/summarize.clj" \
  "$output/control-a.edn" "$output/stages-b.edn" "$output/stages-c.edn" "$output/control-d.edn" \
  "$output/compile-forward/inline-0.edn" "$output/compile-forward/prewarmed-1.edn" \
  "$output/compile-reverse/prewarmed-0.edn" "$output/compile-reverse/inline-1.edn" \
  > "$output/summary.edn"
