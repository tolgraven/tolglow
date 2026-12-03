#!/usr/bin/env bash
set -euo pipefail
repo=/workspace/worktrees/tolglow-850-spatial-look-fallback
out=/workspace/artifacts/tolglow-850-spatial-look-fallback
afterglow=/workspace/worktrees/afterglow-observe-canonical-rig-858
ui=/workspace/worktrees/tolglow-observe-canonical-rig-858
scratch=$(mktemp -d /tmp/tolglow-850-spatial-browser.XXXXXX)
trap 'rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch"/{home,tmp,cache}
export XDG_CACHE_HOME="$scratch/cache"
git -C "$repo" archive HEAD src test resources dev docs | tar -x -C "$scratch"
cd "$scratch"
ln -s /workspace/worktrees/tolglow-airplay-delivery/node_modules .
for asset in js compute/runtime preview.js preview-worker.js airplay.js; do
  mkdir -p "resources/studio/$(dirname "$asset")"
  cp -a "$ui/resources/studio/$asset" "resources/studio/$asset"
done
cp "$out"/studio-capture.{clj,mjs} .
jars=$(tr ':' '\n' < /tmp/tolglow-387-producer-stage-receipts/classpath.txt | awk '/[.]jar$/ { printf "%s:", $0 }')
export TOL850_OUTPUT_DIR="$out"
export TOL850_CLASSPATH="src:src/shared:resources:test:dev:$afterglow/src:$afterglow/resources:$jars"
export JAVA_TOOL_OPTIONS="-XX:+UseSerialGC -XX:ActiveProcessorCount=2 -XX:TieredStopAtLevel=1 -Xmx1000m -Djava.io.tmpdir=$scratch/tmp -Duser.home=$scratch/home"
{
  git -C "$repo" show -s --format='Look backend %H%nTree %T' HEAD
  printf 'Unchanged Studio frontend from master %s\nPaired Afterglow %s\n' 32bf838d1a07ad1b6d64787e194678f6264791b3 "$(git -C "$afterglow" rev-parse HEAD)"
  /usr/bin/chromium --version
  java -version
} > "$out/browser-source.txt" 2>&1
flock -w 600 -o /tmp/tolglow-dec03-owner-tests.lock node studio-capture.mjs "$out"
