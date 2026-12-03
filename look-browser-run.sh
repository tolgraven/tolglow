#!/usr/bin/env bash
set -euo pipefail
repo=/workspace/worktrees/tolglow-850-committed-look
out=/workspace/artifacts/tolglow-850-committed-look
afterglow=b191f62a1a4f48bf97af9c85d461fa2254aa32e6
exec 9>/tmp/tolglow-dec03-owner-tests.lock
flock -w 1800 9
scratch=$(mktemp -d /dev/shm/tol850-browser.XXXXXX)
trap 'rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch"/{source,afterglow,tmp,cache,config,state,lein,user}
export AFTERGLOW_ROOT="$scratch/afterglow" TMPDIR="$scratch/tmp" XDG_CACHE_HOME="$scratch/cache" XDG_CONFIG_HOME="$scratch/config" XDG_STATE_HOME="$scratch/state" LEIN_HOME="$scratch/lein"
export PATH="/workspace/.tools/tolglow-lein:$PATH"
export JAVA_TOOL_OPTIONS="-XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2"
cp /tmp/tolglow-studio-182-evidence/browser-lein/profiles.clj "$LEIN_HOME/"
git --git-dir=/tmp/dec02-glow/graphs/afterglow archive "$afterglow" src resources project.clj | tar -xf - -C "$AFTERGLOW_ROOT"
git -C "$repo" archive HEAD AGENTS.md project.clj package.json package-lock.json shadow-cljs.edn dev js resources src test | tar -xf - -C "$scratch/source"
cd "$scratch/source"
ln -s /workspace/worktrees/tolglow-airplay-delivery/node_modules .
cp /tmp/tol850-look-browser.clj dev/studio/look-browser.clj
cp /tmp/tol850-look-browser.mjs dev/studio/look-browser.mjs
ui=/workspace/worktrees/tolglow-observe-canonical-rig-858
for asset in js compute/runtime preview.js preview-worker.js airplay.js; do
  mkdir -p "resources/studio/$(dirname "$asset")"
  cp -a "$ui/resources/studio/$asset" "resources/studio/$asset"
done
{
  git -C "$repo" show -s --format='Look backend %H%nTree %T' HEAD
  printf 'Unchanged Studio frontend from master %s\nPaired Afterglow %s\n' 32bf838d1a07ad1b6d64787e194678f6264791b3 "$afterglow"
  /usr/bin/chromium --version
  java -version
} > "$out/browser-source.txt" 2>&1
sha256sum resources/studio/js/main.js resources/studio/compute/runtime/transport.js > "$out/browser-assets-sha256.txt"
lein -o classpath "$scratch/classpath" > "$out/browser-classpath.log" 2>&1
export TOL850_OUTPUT_DIR="$out"
export TOL850_CLASSPATH="$(cat "$scratch/classpath")"
export JAVA_TOOL_OPTIONS="$JAVA_TOOL_OPTIONS -Xmx900m -Djava.io.tmpdir=$TMPDIR -Duser.home=$scratch/user"
node dev/studio/look-browser.mjs "$out"
