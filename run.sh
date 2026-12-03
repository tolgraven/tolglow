#!/usr/bin/env bash
set -euo pipefail
out=$(cd "$(dirname "$0")" && pwd)
scratch=$(mktemp -d "${PROFILE_TMPDIR:-${TMPDIR:-/tmp}}/tol973timing.XXXXXX")
trap 'rm -rf "$scratch"' EXIT
base=60cf62606a5339b6d6739d9fec0b4e6b8fbf828c
fork=baf6c3687ebb41400236971a99435c530fb2a937
mkdir -p "$scratch"/{app,fork,qa/tolglow/qa,qa/baseline/audio}
git -C "${TOLGLOW_ROOT:?}" archive "$base" src resources | tar -xf - -C "$scratch/app"
git -C "${AFTERGLOW_ROOT:?}" archive "$fork" src resources | tar -xf - -C "$scratch/fork"
git -C "$TOLGLOW_ROOT" show 6901c0808131b95a98b830dc3c56980b455f3d16:dev/tolglow/qa/audio_lfo.clj > "$scratch/qa/tolglow/qa/audio_lfo.clj"
audio="$scratch/app/src/tolglow/audio"
for file in shape shape_worker capture; do
  sed -E 's/tolglow\.audio\.(shape-worker|capture|shape)([] )]|$)/baseline.audio.\1\2/g' "$audio/$file.clj" > "$scratch/qa/baseline/audio/$file.clj"
done
git -C "$TOLGLOW_ROOT" show 2950ad24ec00780a8f7cff36057b080910c923a8:src/tolglow/audio/shape.clj > "$audio/shape.clj"
(cd "$scratch/app" && git apply "$out/generation-on-guard.patch")
cp="$scratch/qa:$scratch/app/src:$scratch/app/src/shared:$scratch/app/resources:$scratch/fork/src:$scratch/fork/resources:$LEIN_JARS"
if [[ $# -eq 0 ]]; then set -- replay latency shapes; fi
for test in "$@"; do
  case "$test" in replay|latency|shapes) ;; *) exit 2 ;; esac
  java -Xmx768m -XX:ActiveProcessorCount=2 -Djava.awt.headless=true -cp "$cp" clojure.main "$out/$test.clj" > "$out/$test.edn"
done
