#!/usr/bin/env bash
set -euo pipefail
: "${TOLGLOW_ROOT:?Candidate Tolglow checkout containing the guard base}"
: "${LEIN_CLASSPATH:?Classpath for the paired Tolglow/Afterglow sources}"
out=$(cd -- "$(dirname -- "$0")" && pwd)
scratch=$(mktemp -d "${PROFILE_TMPDIR:-/tmp}/tol912-yin.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
base=f5ca78a2c6180f47552ac0564874a3a09f3604e7
mkdir -p "$scratch/reference/audio" "$scratch/cache"
git -C "$TOLGLOW_ROOT" archive HEAD src dev/tolglow test/tolglow resources/tolglow resources/tolglow.edn resources/gpu resources/devices | tar -xf - -C "$scratch"
git -C "$TOLGLOW_ROOT" show "$base:src/tolglow/audio/shape.clj" |
  sed -E 's/tolglow\.audio\.shape/reference.audio.shape/g' > "$scratch/reference/audio/shape.clj"
java -Xmx1g -XX:ActiveProcessorCount=2 -Djava.io.tmpdir="$scratch/cache" -Djava.awt.headless=true \
  -cp "$scratch:$scratch/src:$scratch/src/shared:$scratch/dev:$scratch/test:$scratch/resources:$LEIN_CLASSPATH" clojure.main "$out/${1:-verify}.clj"
