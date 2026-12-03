#!/usr/bin/env bash
set -euo pipefail

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)
tolglow=${1:?Path to a Tolglow clone}
afterglow=${2:?Path to an Afterglow clone}
assets=$(realpath "${3:?Path to the optimized Studio asset archive}")
export TOLGLOW_510_SOURCE_SHA=${TOLGLOW_510_SOURCE_SHA:-dd6ab68ce8f96e404e3d7193aeaea8bdf0966deb}
export TOLGLOW_510_AFTERGLOW_SHA=${TOLGLOW_510_AFTERGLOW_SHA:-e2f156be55e72c87d91221ce38dd0ace3ad51dbd}
export TOLGLOW_510_COMPILED_SHA=acf9719de10b776d0d7cfef9f30c8f7ca736425c

git -C "$tolglow" diff --exit-code "$TOLGLOW_510_COMPILED_SHA" "$TOLGLOW_510_SOURCE_SHA" -- \
  src/studio src/shared resources/studio dev/studio dev/tolglow/build_manifest.clj \
  package.json package-lock.json shadow-cljs.edn project.clj

scratch=$(mktemp -d "${TOLGLOW_510_TMPDIR:-/dev/shm}/tolglow-510-conflict.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
export AFTERGLOW_ROOT="$scratch/afterglow" XDG_CACHE_HOME="$scratch/cache" TMPDIR="$scratch/tmp"
export TOLGLOW_510_FRAMES="$scratch/frames"
mkdir -p "$AFTERGLOW_ROOT" "$XDG_CACHE_HOME" "$TMPDIR" "$scratch/tolglow"
mkdir "$TOLGLOW_510_FRAMES"
git -C "$tolglow" archive "$TOLGLOW_510_SOURCE_SHA" src resources dev test project.clj | tar -xf - -C "$scratch/tolglow"
git -C "$afterglow" archive "$TOLGLOW_510_AFTERGLOW_SHA" src resources project.clj | tar -xf - -C "$AFTERGLOW_ROOT"
cd "$scratch/tolglow"
tar -xzf "$assets" -C resources/studio
printf '%s  %s\n' 29465f3b2e65f3eec2434e061e4fc59f4b11b5736a1e8a03e30acb1a12e9940d resources/studio/js/main.js | sha256sum -c -
lein -o classpath "$scratch/classpath"
java -Djava.io.tmpdir="$TMPDIR" -Djava.awt.headless=true -XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 \
  -Xms96m -Xmx640m -cp "$(cat "$scratch/classpath")" clojure.main "$here/conflict-host.clj" \
  "$here/conflict-browser.mjs" "$here"
ffmpeg -hide_banner -loglevel error -y -framerate 10 -i "$TOLGLOW_510_FRAMES/%04d.jpg" \
  -vf 'scale=920:-2,tpad=stop_mode=clone:stop_duration=1.5,split[a][b];[a]palettegen[p];[b][p]paletteuse' \
  -loop 0 "$here/studio-history-conflict.gif"
