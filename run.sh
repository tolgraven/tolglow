#!/usr/bin/env bash
set -euo pipefail

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)
tolglow=${1:?Path to a Tolglow clone}
afterglow=${2:?Path to an Afterglow clone}
assets=${3:?Path to the optimized Studio asset archive}
output=${4:-$here}
mkdir -p "$output"
output=$(cd "$output" && pwd -P)
assets=$(realpath "$assets")
export TOLGLOW_510_SOURCE_SHA=53380b550a044f70187c98bc6c1502f643601fad
export TOLGLOW_510_AFTERGLOW_SHA=7cb560a92686aab8e034f15b3aa77c69efe76ddf
export TOLGLOW_510_COMPILED_SHA=acf9719de10b776d0d7cfef9f30c8f7ca736425c

git -C "$tolglow" diff --exit-code "$TOLGLOW_510_COMPILED_SHA" "$TOLGLOW_510_SOURCE_SHA" -- \
  src/studio src/shared resources/studio dev/studio dev/tolglow/build_manifest.clj \
  package.json package-lock.json shadow-cljs.edn project.clj .github/workflows/tests.yml

scratch=$(mktemp -d "${TOLGLOW_510_TMPDIR:-/dev/shm}/tolglow-510.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
export AFTERGLOW_ROOT="$scratch/afterglow" XDG_CACHE_HOME="$scratch/cache" TMPDIR="$scratch/tmp"
mkdir -p "$AFTERGLOW_ROOT" "$XDG_CACHE_HOME" "$TMPDIR" "$scratch/tolglow" "$scratch/frames"
git -C "$tolglow" archive "$TOLGLOW_510_SOURCE_SHA" src resources dev test project.clj | tar -xf - -C "$scratch/tolglow"
git -C "$afterglow" archive "$TOLGLOW_510_AFTERGLOW_SHA" src resources project.clj | tar -xf - -C "$AFTERGLOW_ROOT"
cd "$scratch/tolglow"
tar -xzf "$assets" -C resources/studio
printf '%s  %s\n' 29465f3b2e65f3eec2434e061e4fc59f4b11b5736a1e8a03e30acb1a12e9940d resources/studio/js/main.js | sha256sum -c -
lein -o classpath "$scratch/classpath"
classpath=$(cat "$scratch/classpath")
java -Djava.io.tmpdir="$TMPDIR" -Djava.awt.headless=true -XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 \
  -Xms96m -Xmx640m -cp "$classpath" clojure.main "$here/history-host.clj" \
  "$here/history-browser.mjs" "$output" "$scratch/frames"
ffmpeg -hide_banner -loglevel error -y -framerate 4 -i "$scratch/frames/%04d.jpg" \
  -vf 'scale=960:-2' -c:v libx264 -movflags +faststart -pix_fmt yuv420p "$output/operator-history.mp4"
