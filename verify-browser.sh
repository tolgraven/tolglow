#!/usr/bin/env bash
set -euo pipefail
repo=/workspace/worktrees/tolglow-audio-lfo-knobs-reconciliation-877
out=/workspace/artifacts/tolglow-1165-review-fixes
bundle=/workspace/artifacts/tolglow-877-reconciliation/exact
prior=48c5b51fb03c1e4b5d914c77d41f419f717b97ec
candidate=${1:-574a4ca18d8c4e389ace031e1cadfbff20c095d2}
master=e1d0f914d97cbaa77e6636006d4a389c0ae67767
before_companion=36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924
companion=3895916f043771ccb8765b3af5167b30acf510ee
merged=$(git -C "$repo" merge-tree --write-tree "$master" "$candidate")
git -C "$repo" diff --quiet "$prior" "$merged" -- src/studio src/shared resources/studio js shadow-cljs.edn package.json package-lock.json
[[ -z $(git -C /workspace/afterglow diff --name-only "$before_companion" "$companion" -- ':(glob)src/**/*.cljs' ':(glob)src/**/*.cljc') ]]
stage=$(mktemp -d /dev/shm/pr1165-review-browser.XXXXXX)
mkdir -p "$stage"/{source,afterglow,home,tmp,control}
trap 'rm -rf -- "$stage"' EXIT
git -C "$repo" archive "$merged" src resources dev project.clj | tar -xf - -C "$stage/source"
git -C /workspace/afterglow archive "$companion" src resources | tar -xf - -C "$stage/afterglow"
cd "$stage/source"
ln -s /workspace/worktrees/tolglow-studio-182-current-master/node_modules node_modules
tar -xzf "$bundle/studio-assets.tgz"
sha256sum --check "$bundle/bundle.sha256" > "$out/browser-bundle.log"
cp "$out/browser.mjs" .
jars=$(tr ':' '\n' < /tmp/tolglow-387-producer-stage-receipts/classpath.txt | awk '/[.]jar$/ { printf "%s:", $0 }')
export CLASSPATH="src:src/shared:resources:dev:$stage/afterglow/src:$stage/afterglow/resources:$jars"
export JAVA_TOOL_OPTIONS="-XX:+UseSerialGC -XX:ActiveProcessorCount=2 -XX:TieredStopAtLevel=1 -Xmx900m -Duser.home=$stage/home -Djava.io.tmpdir=$stage/tmp"
export CONTROL="$stage/control" EVIDENCE="$out/browser"
exec 8>/tmp/tolglow-dec03-owner-tests.lock
flock 8
java clojure.main "$out/browser-host.clj" > "$out/browser-host.log" 2>&1 &
server=$!
trap 'touch "$CONTROL/stop"; wait "$server" || true; rm -rf -- "$stage"' EXIT
timeout 155 node browser.mjs 2>&1 | tee "$out/browser.log"
