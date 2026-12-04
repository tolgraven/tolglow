#!/usr/bin/env bash
set -euo pipefail

root=$(cd "$(dirname "$0")" && pwd)
app=${TOLGLOW_ROOT:?Set TOLGLOW_ROOT to the Tolglow Git checkout}
fork=${AFTERGLOW_ROOT:?Set AFTERGLOW_ROOT to the Afterglow Git checkout}
jars=${LEIN_JARS:?Set LEIN_JARS to all JAR entries from the paired Leiningen classpath}
mode=${1:?Use check or trace}
master=2b0dbd45d3a52b8569ad0d9e6fb746122eb3946c
guard=2950ad24ec00780a8f7cff36057b080910c923a8
yin=8c2698200af525b07de84ae9cda92b42d3c83fb3
afterglow=b191f62a1a4f48bf97af9c85d461fa2254aa32e6
qa=6901c0808131b95a98b830dc3c56980b455f3d16
recipe=1298e9a4c31ae19416ea4f7ed0e1f8203dc5baf5
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tol912-worker-stages.XXXXXX")
trap 'rm -rf "$scratch"' EXIT
mkdir -p "$scratch"/{fork,qa/tolglow/qa}

git -C "$app" archive "$master" src resources | tar -xf - -C "$scratch"
git -C "$fork" archive "$afterglow" src resources | tar -xf - -C "$scratch/fork"
git -C "$app" show "$qa:dev/tolglow/qa/audio_lfo.clj" > "$scratch/qa/tolglow/qa/audio_lfo.clj"
git -C "$app" show "$guard:src/tolglow/audio/shape.clj" > "$scratch/src/tolglow/audio/shape.clj"
git -C "$app" show "$recipe:generation-on-guard.patch" | (cd "$scratch" && git apply)
git -C "$app" diff "$yin^" "$yin" -- src/tolglow/audio/shape.clj | (cd "$scratch" && git apply)
git -C "$app" show "$recipe:difference-kernel.patch" | (cd "$scratch" && git apply)
(cd "$scratch" && git apply "$root/worker-stages.patch")

cp="$scratch/qa:$scratch/src:$scratch/src/shared:$scratch/resources:$scratch/fork/src:$scratch/fork/resources:$jars"
java -Xms768m -Xmx768m -XX:ActiveProcessorCount=2 -Djava.awt.headless=true \
  -cp "$cp" clojure.main "$root/trace.clj" "$mode"
