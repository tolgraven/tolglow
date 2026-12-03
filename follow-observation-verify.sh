#!/usr/bin/env bash
set -euo pipefail
repo=/tmp/tol1116-studio-follow-controls
backend_repo=/tmp/tolglow-observation-follow-1116
ui=${1:?UI revision}
backend=${2:?backend revision}
artifact=${3:?artifact directory}
mode=${4:-full}
paired=b191f62a1a4f48bf97af9c85d461fa2254aa32e6
mkdir -p "$artifact"
exec 9>/tmp/tolglow-dec03-owner-tests.lock
flock -w 1800 9
scratch=$(mktemp -d /dev/shm/tol1116-studio.XXXXXX)
trap 'printf "verification-exit=%s\n" "$?" > "$artifact/$mode-exit.log"; rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch"/{source,paired,tmp,cache,state,lein}
export AFTERGLOW_ROOT="$scratch/paired" TMPDIR="$scratch/tmp" XDG_CACHE_HOME="$scratch/cache" XDG_STATE_HOME="$scratch/state" LEIN_HOME="$scratch/lein"
export PATH="/workspace/.tools/tolglow-lein:$PATH"
export JAVA_TOOL_OPTIONS='-XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2'
cp /tmp/tolglow-studio-182-evidence/browser-lein/profiles.clj "$LEIN_HOME/"
git --git-dir=/tmp/dec02-glow/graphs/afterglow archive "$paired" src resources project.clj | tar -xf - -C "$AFTERGLOW_ROOT"
git -C "$repo" archive "$ui" AGENTS.md project.clj package.json package-lock.json shadow-cljs.edn dev js resources src test | tar -xf - -C "$scratch/source"
cd "$scratch/source"
ln -s /workspace/worktrees/tolglow-airplay-delivery/node_modules .
if [[ "$mode" == full ]]; then
  {
    git -C "$repo" show -s --format='Studio UI %H%nTree %T' "$ui"
    printf 'Paired Afterglow %s\n' "$paired"
    /usr/bin/chromium --version
    java -version
  } > "$artifact/build-source.txt" 2>&1
  JAVA_TOOL_OPTIONS="$JAVA_TOOL_OPTIONS -Xmx1550m -XX:+UseSerialGC" npm run studio:test > "$artifact/studio-test.log" 2>&1
  JAVA_TOOL_OPTIONS="$JAVA_TOOL_OPTIONS -Xmx1680m -XX:+UseSerialGC" npm run studio:build > "$artifact/studio-build.log" 2>&1
  sha256sum resources/studio/js/main.js resources/studio/compute/runtime/transport.js > "$artifact/build-assets-sha256.txt"
  tar -czf "$artifact/optimized-assets.tgz" resources/studio/js resources/studio/compute/runtime resources/studio/preview.js resources/studio/preview-worker.js resources/studio/airplay.js
else
  tar -xf "$artifact/optimized-assets.tgz"
fi
# Temporary acceptance overlay. This archive contributes only changed runtime/schema paths from #1121.
base=$(git -C "$backend_repo" merge-base "$ui" "$backend")
mapfile -t overlay < <(git -C "$backend_repo" diff --name-only "$base" "$backend" -- src/tolglow resources/agent)
test "${#overlay[@]}" -gt 0
{
  printf 'Studio UI %s\nBackend overlay %s\nPaired Afterglow %s\n' "$ui" "$backend" "$paired"
  printf 'Overlay on disposable capture host\n'
  printf '%s\n' "${overlay[@]}"
} > "$artifact/browser-source.txt"
git -C "$backend_repo" archive "$backend" "${overlay[@]}" | tar -xf -
sha256sum resources/studio/js/main.js resources/studio/compute/runtime/transport.js > "$artifact/browser-assets-sha256.txt"
cmp "$artifact/browser-assets-sha256.txt" "$artifact/build-assets-sha256.txt"
cp /tmp/tol1116-studio-follow-qa.clj dev/tolglow/qa/follow_observation.clj
cp /tmp/tol1116-studio-follow-qa.mjs dev/studio/follow-observation-qa.mjs
lein -o classpath "$scratch/classpath" > "$artifact/classpath.log" 2>&1
export TOL1116_JAVA_CLASSPATH="$(cat "$scratch/classpath")"
node dev/studio/follow-observation-qa.mjs "$artifact" > "$artifact/browser.log" 2>&1
