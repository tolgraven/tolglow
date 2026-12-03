#!/usr/bin/env bash
set -euo pipefail

: "${TOLGLOW_ROOT:?Tolglow checkout with the published evidence and source commits}"
: "${AFTERGLOW_ROOT:?Afterglow checkout with the paired source commit}"
: "${CLOJURE_CLASSPATH:?Classpath containing Clojure 1.12.7 and its spec dependencies}"

report=$(cd -- "$(dirname -- "$0")" && pwd)
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tol912-plucks.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
afterglow=8c4cb0646dbf185c70d39b3b1cd267f87eb602e9
evidence=0b4310086ea552735c556ac740396d84911af069
guard=2950ad24ec00780a8f7cff36057b080910c923a8
master=f23d41127e4ae3761e4128469f011c564eec6624
mkdir -p "$scratch/tolglow/audio" "$scratch/afterglow"
git -C "$AFTERGLOW_ROOT" show "$afterglow:src/afterglow/time.clj" > "$scratch/afterglow/time.clj"

run_case() {
  local mode=$1 revision=$2 reference=$3
  for ns in fixtures shape; do
    git -C "$TOLGLOW_ROOT" show "$revision:src/tolglow/audio/$ns.clj" > "$scratch/tolglow/audio/$ns.clj"
  done
  git -C "$TOLGLOW_ROOT" show "$evidence:offset-sweep-2026-12-03/$reference" > "$scratch/$reference"
  java -Xms64m -Xmx512m -XX:ActiveProcessorCount=2 -XX:TieredStopAtLevel=1 -cp "$scratch:$CLOJURE_CLASSPATH" \
    clojure.main "$report/probe.clj" "$mode" "$scratch/$reference"
}

run_case guard "$guard" replay.edn
run_case master "$master" master-zero.edn
