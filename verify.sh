#!/usr/bin/env bash
set -euo pipefail
repo=/workspace/worktrees/tolglow-1138
evidence=/workspace/artifacts/tolglow-1138-candidate-comparison
original=/workspace/artifacts/tolglow-850-hypothetical-look/exact-browser
revision=${1:-HEAD}
pin=36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924
stage=$(mktemp -d /dev/shm/tolglow-1138-release.XXXXXX)
trap 'rm -rf -- "$stage"' EXIT
mkdir -p "$stage"/{afterglow,source,home,tmp,cache,lein}
git -C "$repo" archive "$revision" src test dev resources js bin project.clj package.json package-lock.json shadow-cljs.edn | tar -xf - -C "$stage/source"
git -C /workspace/afterglow archive "$pin" src resources project.clj | tar -xf - -C "$stage/afterglow"
cp /tmp/tolglow-studio-182-evidence/browser-lein/profiles.clj "$stage/lein/"
{
  git -C "$repo" show -s --format='Tolglow %H%nTree %T' "$revision"
  if [[ -n "${TOL1138_BUNDLE_REVISION:-}" ]]; then
    printf 'Optimized JavaScript and Studio tests from %s (identical build sources)\n' "$TOL1138_BUNDLE_REVISION"
  fi
  printf 'Afterglow %s\n' "$pin"
  java -version
  /usr/bin/chromium --version
} > "$evidence/browser-source.txt" 2>&1
cd "$stage/source"
ln -s /workspace/worktrees/tolglow-airplay-delivery/node_modules node_modules
export AFTERGLOW_ROOT="$stage/afterglow" XDG_CACHE_HOME="$stage/cache" TMPDIR="$stage/tmp" LEIN_HOME="$stage/lein"
export PATH="/workspace/.tools/tolglow-lein:$PATH"
export JAVA_TOOL_OPTIONS="-XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 -Xmx1900m -Djava.io.tmpdir=$TMPDIR"
exec 9>/tmp/tolglow-dec03-owner-tests.lock
flock -w 1800 9
if [[ -z "${TOL1138_RETRY_RELEASE:-}" ]]; then
  npm run studio:build > "$evidence/studio-build.log" 2>&1
  sha256sum resources/studio/{js/main.js,debug.css,preview.js,compute/runtime/transport.js} > "$evidence/assets.sha256"
  npm run studio:test > "$evidence/studio-test.log" 2>&1
else
  tar -xf "$TOL1138_RETRY_RELEASE" -C resources/studio
  if [[ -n "${TOL1138_BUNDLE_REVISION:-}" ]]; then
    test "$(git -C "$repo" diff --name-only "$TOL1138_BUNDLE_REVISION" "$revision")" = resources/studio/debug.css
    awk '$2 != "resources/studio/debug.css"' "$evidence/initial-assets.sha256" | sha256sum --check
    sha256sum resources/studio/{js/main.js,debug.css,preview.js,compute/runtime/transport.js} > "$evidence/assets.sha256"
  else
    sha256sum --check "$evidence/assets.sha256"
  fi
fi
export TOL1138_TRANSIT_JS=/tmp/tolglow-438-browser-deps/node_modules/transit-js
cp "$evidence/studio-comparison.mjs" .
sed '/^(let \[archive/,/^$/d' "$original/studio-capture.clj" > "$stage/studio-capture.clj"
jars=$(tr ':' '\n' < /tmp/tolglow-387-producer-stage-receipts/classpath.txt | awk '/[.]jar$/ { printf "%s:", $0 }')
export TOL1138_CLASSPATH="src:src/shared:resources:test:dev:$AFTERGLOW_ROOT/src:$AFTERGLOW_ROOT/resources:$jars"
export JAVA_TOOL_OPTIONS="-XX:+UseSerialGC -XX:ActiveProcessorCount=2 -XX:TieredStopAtLevel=1 -Xmx1000m -Duser.home=$stage/home -Djava.io.tmpdir=$TMPDIR"
node studio-comparison.mjs "$evidence" "$stage/studio-capture.clj" "$original" > "$evidence/browser.log" 2>&1
cat "$evidence/browser.log"
