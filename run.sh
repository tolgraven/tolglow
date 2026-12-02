#!/usr/bin/env bash
set -euo pipefail
export GIT_NO_LAZY_FETCH=1
proof=/tmp/tol530-cross-cue-replay
product=/tmp/tol530-room-overlay
afterglow=/tmp/afterglow-530-touch-owner
source_bundle=/tmp/tol530-room-replay/snapshot
paired_resources=/tmp/tol693-preview/afterglow
out="$proof/$1"
snapshot="$source_bundle"
paired="$out/afterglow"
export TOL530_PRODUCT_SHA="$(git -C "$product" rev-parse "$2^{commit}")"
export TOL530_AFTERGLOW_SHA="$(git -C "$afterglow" rev-parse "$3^{commit}")"
mkdir -p "$paired" "$out/replay-temp"
export TMPDIR="$out/replay-temp"
trap 'rm -rf "$out/replay-temp"' EXIT
printf 'Tolglow %s\nAfterglow %s\n' "$TOL530_PRODUCT_SHA" "$TOL530_AFTERGLOW_SHA" > "$out/revisions.txt"
afterglow_source="$afterglow/src"
if [[ "$TOL530_AFTERGLOW_SHA" == "$(git -C "$afterglow" rev-parse b2acbb23)" ]]; then
  afterglow_source="$paired_resources/src"
fi
mkdir -p "$paired/src"
cp -a "$afterglow_source/." "$paired/src/"
git -C "$afterglow" diff --exit-code b2acbb23 "$TOL530_AFTERGLOW_SHA" -- resources project.clj
git -C "$product" diff --exit-code 0a4d6cf5 "$TOL530_PRODUCT_SHA" -- src resources
git -C "$product" diff --exit-code "$TOL530_PRODUCT_SHA" -- resources
git -C "$product" ls-tree -r "$TOL530_PRODUCT_SHA" src > "$out/tolglow-source-blobs.txt"
python "$proof/verify-source.py" "$out/tolglow-source-blobs.txt" "$snapshot" > "$out/tolglow-source-verification.log"
git -C "$afterglow" ls-tree -r "$TOL530_AFTERGLOW_SHA" src > "$out/afterglow-source-blobs.txt"
git -C "$afterglow" ls-tree -r "$TOL530_AFTERGLOW_SHA" resources > "$out/afterglow-resource-blobs.txt"
python "$proof/verify-source.py" "$out/afterglow-source-blobs.txt" "$paired" > "$out/afterglow-source-verification.log"
python "$proof/verify-source.py" "$out/afterglow-resource-blobs.txt" "$paired_resources" >> "$out/afterglow-source-verification.log"
(cd "$source_bundle"; sha256sum -c /tmp/tol530-room-replay/final-0a4d6cf5/assets.sha256) > "$out/bundle-verification.log"
deps="$(tr : '\n' </tmp/tol693-preview/lein-jvm-cp | sed -n '/\.jar$/p' | paste -sd:)"
export TOL530_PLAYWRIGHT="$source_bundle/node_modules/playwright-core"
export TOL530_PRODUCT_WORKER="$snapshot/worker.cjs"
export TOL530_OBSERVER="$proof/observe-worker.cjs"
export TOL530_BROWSER_METADATA="$out/browser.jsonl"
: >"$TOL530_BROWSER_METADATA"
classpath="$snapshot/src:$snapshot/src/shared:$source_bundle/bundle:$snapshot/resources:$product/resources:$paired/src:$paired_resources/resources:$deps"
cd "$snapshot"
java -Djava.awt.headless=true -Xmx1g -cp "$classpath" clojure.main "$proof/replay.clj" "$out" >"$out/replay.log" 2>&1
