#!/usr/bin/env bash
set -euo pipefail
here=$(cd -- "$(dirname -- "$0")" && pwd)
tolglow=${TOLGLOW_REPO:-../tolglow}
afterglow=${AFTERGLOW_REPO:-../afterglow}
tolglow=$(cd "$tolglow" && pwd)
afterglow=$(cd "$afterglow" && pwd)
base=7c839b8c6d191c2a01847c4265217006ae7638f9
original=6937b655a936d87a68fae6bbfd21105e981d4e00
candidate=5be145e9eaca7a94788a0accbdd113f1d8bdef3e
paired=dde534b4618eab0747e04ef53177df9b087c9127
scratch=$(mktemp -d "${GRID_TMP_ROOT:-/dev/shm}/tl-grid-lease.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch"/{tolglow,afterglow,lein,tmp,java-home,overlay/tolglow}
export AFTERGLOW_ROOT="$scratch/afterglow" TMPDIR="$scratch/tmp" XDG_CACHE_HOME="$scratch/cache"
export LEIN_HOME="$scratch/lein"
lein=${LEIN_BIN:-lein}
if [[ -n ${GRID_M2:-} ]]; then
  printf '{:user {:local-repo "%s"}}\n' "$GRID_M2" > "$LEIN_HOME/profiles.clj"
fi
git -C "$tolglow" archive "$base" src/tolglow src/shared dev resources project.clj | tar -xf - -C "$scratch/tolglow"
git -C "$afterglow" archive "$paired" src resources project.clj | tar -xf - -C "$AFTERGLOW_ROOT"
git -C "$tolglow" show "$candidate:src/tolglow/cue_timing.clj" > "$scratch/overlay/tolglow/cue_timing.clj"
# Independently apply the original production hunk and verify the resulting source.
mkdir -p "$scratch/patch-check/src/tolglow"
cp "$scratch/tolglow/src/tolglow/cue_timing.clj" "$scratch/patch-check/src/tolglow/"
git -C "$tolglow" diff "$original^" "$original" -- src/tolglow/cue_timing.clj | (cd "$scratch/patch-check" && git apply)
cmp "$scratch/patch-check/src/tolglow/cue_timing.clj" "$scratch/overlay/tolglow/cue_timing.clj"
cd "$scratch/tolglow"
classpath=$("$lein" -o classpath)
if [[ ${1:-} == classpath ]]; then
  printf 'Canonical classpath resolved with %d chars\n' "${#classpath}"
  exit
fi
runs=( "$@" )
if ((${#runs[@]} == 0)); then runs=( stock guard guard stock ); fi
printf 'Tolglow %s candidate %s original %s Afterglow %s\n' "$base" "$candidate" "$original" "$paired"
sha256sum src/tolglow/cue_timing.clj "$scratch/overlay/tolglow/cue_timing.clj"
java -version
uname -srmo
lscpu | sed -n '/Model name/p'
for index in "${!runs[@]}"; do
  run=$((index + ${GRID_FORK_OFFSET:-0}))
  arm=${runs[$index]}
  case "$arm" in
    stock) arm_classpath="$classpath" ;;
    guard) arm_classpath="$scratch/overlay:$classpath" ;;
    *) printf 'Invalid arm %s\n' "$arm" >&2; exit 2 ;;
  esac
  printf 'Starting fork %s (%s) at %s, load %s\n' "$run" "$arm" "$(date -u +%FT%TZ)" "$(cat /proc/loadavg)"
  java -XX:ActiveProcessorCount=2 -XX:+UseSerialGC -Xms768m -Xmx768m -Djava.awt.headless=true \
    -Duser.home="$scratch/java-home" -Djava.io.tmpdir="$TMPDIR" -cp "$arm_classpath" \
    clojure.main "$here/probe.clj" "$arm" "$run" | tee "$here/fork-$run-$arm.tsv"
  printf 'Finished fork %s (%s) at %s, load %s\n' "$run" "$arm" "$(date -u +%FT%TZ)" "$(cat /proc/loadavg)"
done
