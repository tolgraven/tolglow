#!/usr/bin/env bash
set -euo pipefail
repo=/workspace/worktrees/tolglow-850-hypothetical-look
evidence=/workspace/artifacts/tolglow-850-hypothetical-look
release=3b1590dca26364a82cf03c35cf1eb92a022bb2b5
revision=${1:-HEAD}
pin=36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924
git -C "$repo" diff --exit-code "$release" "$revision" -- src/studio src/shared resources/studio js project.clj package.json package-lock.json shadow-cljs.edn
stage=$(mktemp -d /dev/shm/tolglow-850-exact-browser.XXXXXX)
trap 'rm -rf -- "$stage"' EXIT
mkdir -p "$stage"/{afterglow,source,home,tmp,cache}
output="$evidence/exact-browser"
mkdir -p "$output"
git -C "$repo" archive "$revision" src test dev resources | tar -xf - -C "$stage/source"
git -C /workspace/afterglow archive "$pin" src resources | tar -xf - -C "$stage/afterglow"
cp "$evidence/studio-capture.clj" "$output/"
{
  git -C "$repo" show -s --format='Tolglow runtime %H%nTree %T' "$revision"
  printf 'Unchanged production Studio inputs from %s\nAfterglow %s\n' "$release" "$pin"
  java -version
  /usr/bin/chromium --version
} > "$output/browser-source.txt" 2>&1
cd "$stage/source"
ln -s /workspace/worktrees/tolglow-airplay-delivery/node_modules node_modules
cp "$evidence/studio-capture.mjs" .
tar -xf "$evidence/.studio-release.tar" -C resources/studio
sha256sum --check "$evidence/assets.sha256"
export XDG_CACHE_HOME="$stage/cache" TMPDIR="$stage/tmp"
jars=$(tr ':' '\n' < /tmp/tolglow-387-producer-stage-receipts/classpath.txt | awk '/[.]jar$/ { printf "%s:", $0 }')
export TOL850_CLASSPATH="src:src/shared:resources:test:dev:$stage/afterglow/src:$stage/afterglow/resources:$jars"
export JAVA_TOOL_OPTIONS="-XX:+UseSerialGC -XX:ActiveProcessorCount=2 -XX:TieredStopAtLevel=1 -Xmx1000m -Duser.home=$stage/home -Djava.io.tmpdir=$TMPDIR"
flock -w 900 -o /tmp/tolglow-dec03-owner-tests.lock node studio-capture.mjs "$output" > "$output/browser.log" 2>&1
cat "$output/browser.log"
