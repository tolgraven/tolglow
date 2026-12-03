#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 4 ]]; then
  printf 'Usage: %s <tolglow-checkout> <afterglow-checkout> <output-directory> <verify|paced|paced-reversed>\n' "$0" >&2
  exit 2
fi
here=$(cd "$(dirname "$0")" && pwd)
source=$(cd "$1" && pwd)
companion=$(cd "$2" && pwd)
output=$3
mode=$4
case "$mode" in
  verify|paced|paced-reversed) ;;
  *) printf 'Unknown mode %s\n' "$mode" >&2; exit 2 ;;
esac
mkdir -p "$output"
output=$(cd "$output" && pwd)

master=b38656bd13cbd0aa459de6b3639fdcd0274a0fbd
pin=baf6c3687ebb41400236971a99435c530fb2a937
expected_tree=46cb6e13095e2681312e7455f2e80dd91355f171
scratch=$(mktemp -d "${PROFILE_TMPDIR:-${TMPDIR:-/tmp}}/tol912-yin-standalone.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch/candidate" "$scratch/afterglow" "$scratch/reference/audio" "$scratch/tmp"

git -C "$source" archive "$master" | tar -xf - -C "$scratch/candidate"
git -C "$companion" archive "$pin" | tar -xf - -C "$scratch/afterglow"
git -C "$source" show "$master:src/tolglow/audio/shape.clj" |
  sed -E 's/tolglow\.audio\.shape/reference.audio.shape/g' > "$scratch/reference/audio/shape.clj"
git -C "$scratch/candidate" init -q
gzip -dc "$here/standalone.patch.gz" | git -C "$scratch/candidate" -c core.autocrlf=false apply -
git -C "$scratch/candidate" -c core.autocrlf=false add -f -A
actual_tree=$(git -C "$scratch/candidate" write-tree)
test "$actual_tree" = "$expected_tree"

export AFTERGLOW_ROOT="$scratch/afterglow" TMPDIR="$scratch/tmp"
cd "$scratch/candidate"
{
  printf 'Baseline %s\nStandalone tree %s\nAfterglow %s\nMode %s\n' "$master" "$actual_tree" "$pin" "$mode"
  date -u '+%Y-%m-%dT%H:%M:%SZ'
  uname -sm
  if [[ $(uname -s) = Darwin ]]; then
    sysctl -n hw.model
    sysctl -n machdep.cpu.brand_string
  fi
  java -version
  uptime
} > "$output/$mode.host.log" 2>&1
"${LEIN_BIN:-lein}" -o classpath "$scratch/classpath" > "$output/$mode.classpath.log" 2>&1
classpath="$scratch:$(cat "$scratch/classpath")"
jvm=(-Xmx1g -XX:ActiveProcessorCount=2 -Djava.awt.headless=true "-Djava.io.tmpdir=$TMPDIR" -cp "$classpath" clojure.main)
if [[ "$mode" = verify ]]; then
  java "${jvm[@]}" -i "$here/verify.clj" "$here/sub-and-release.clj" > "$output/$mode.log" 2>&1
else
  java "${jvm[@]}" "$here/paced.clj" "$mode" > "$output/$mode.log" 2>&1
fi
uptime >> "$output/$mode.host.log"
printf 'Saved %s\n' "$output/$mode.log"
