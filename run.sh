#!/usr/bin/env bash
set -euo pipefail
: "${TOLGLOW_ROOT:?Path to a Tolglow checkout containing the source pins}"
: "${LEIN_CLASSPATH:?Classpath for the paired #973 candidate and Afterglow}"
out=$(cd -- "$(dirname -- "$0")" && pwd)
scratch=$(mktemp -d "${PROFILE_TMPDIR:-/tmp}/tol973-shape-publication.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
base=5558fc51beb82393f485ecb405d52826e2298025
candidate=f5ca78a2c6180f47552ac0564874a3a09f3604e7
archive=6901c0808131b95a98b830dc3c56980b455f3d16
mkdir -p "$scratch/baseline/audio" "$scratch/tolglow/qa"
git -C "$TOLGLOW_ROOT" archive "$candidate" src | tar -xf - -C "$scratch"
git -C "$TOLGLOW_ROOT" show "$base:src/tolglow/audio/shape.clj" |
  sed -E 's/tolglow\.audio\.shape/baseline.audio.shape/g' > "$scratch/baseline/audio/shape.clj"
git -C "$TOLGLOW_ROOT" show "$archive:dev/tolglow/qa/audio_lfo.clj" > "$scratch/tolglow/qa/audio_lfo.clj"
java -Xmx768m -XX:ActiveProcessorCount=2 -Djava.awt.headless=true \
  -cp "$scratch:$scratch/src:$scratch/src/shared:$LEIN_CLASSPATH" clojure.main "$out/latency.clj"
