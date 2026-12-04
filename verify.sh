#!/usr/bin/env bash
set -euo pipefail
repo=/workspace/worktrees/tolglow-audio-lfo-knobs-reconciliation-877
out=/workspace/artifacts/tolglow-1165-review-fixes
prior=48c5b51fb03c1e4b5d914c77d41f419f717b97ec
candidate=${1:-574a4ca18d8c4e389ace031e1cadfbff20c095d2}
master=e1d0f914d97cbaa77e6636006d4a389c0ae67767
old_companion=36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924
new_companion=3895916f043771ccb8765b3af5167b30acf510ee
merged=$(git -C "$repo" merge-tree --write-tree "$master" "$candidate")
stage=$(mktemp -d /dev/shm/pr1165-review-fixes.XXXXXX)
mkdir -p "$stage"/{old,merged,old-companion,new-companion,tmp,home}
trap 'rm -rf -- "$stage"' EXIT
printf 'Prior %s\nCandidate %s\nMaster %s\nMerge tree %s\nPrior companion %s\nMerged companion %s\n' "$prior" "$candidate" "$master" "$merged" "$old_companion" "$new_companion" > "$out/source.txt"
git -C "$repo" archive "$prior" src resources dev test | tar -xf - -C "$stage/old"
git -C "$repo" archive "$merged" src resources dev test | tar -xf - -C "$stage/merged"
git -C /workspace/afterglow archive "$old_companion" src resources | tar -xf - -C "$stage/old-companion"
git -C /workspace/afterglow archive "$new_companion" src resources | tar -xf - -C "$stage/new-companion"
for path in test/tolglow/audio_lfo_knobs_test.clj test/tolglow/studio/stem_routing_host_test.clj; do
  git -C "$repo" show "$candidate:$path" > "$stage/old/$path"
done
export JAVA_TOOL_OPTIONS="-XX:+UseSerialGC -XX:ActiveProcessorCount=2 -XX:TieredStopAtLevel=1 -Xmx900m -Duser.home=$stage/home -Djava.io.tmpdir=$stage/tmp"
jars=$(tr ':' '\n' < /tmp/tolglow-387-producer-stage-receipts/classpath.txt | awk '/[.]jar$/ { printf "%s:", $0 }')
exec 8>/tmp/tolglow-dec03-owner-tests.lock
{
  cd "$stage/old"
  export CLASSPATH="src:src/shared:resources:dev:test:$stage/old-companion/src:$stage/old-companion/resources:$jars"
  flock 8
  java clojure.main -e "(require 'clojure.test 'tolglow.audio-lfo-knobs-test 'tolglow.studio.stem-routing-host-test) (let [vars [#'tolglow.audio-lfo-knobs-test/a-knob-commits-beats-even-when-the-current-bar-duration-matches #'tolglow.studio.stem-routing-host-test/saving-a-patch-never-retargets-a-missing-knob-to-its-typed-namesake #'tolglow.studio.stem-routing-host-test/a-refused-repl-stem-save-leaves-the-previous-patch-disabled] results (mapv (fn [test] (binding [clojure.test/*report-counters* (ref clojure.test/*initial-report-counters*)] (clojure.test/test-vars [test]) (let [result @clojure.test/*report-counters*] (println (:name (meta test)) result) result))) vars)] (shutdown-agents) (System/exit (if (every? #(and (pos? (:fail %)) (zero? (:error %))) results) 0 1)))" 2>&1 | tee "$out/before.log"
  flock -u 8
}
{
  cd "$stage/merged"
  export CLASSPATH="src:src/shared:resources:dev:test:$stage/new-companion/src:$stage/new-companion/resources:$jars"
  flock 8
  java clojure.main -e "(require 'clojure.test 'tolglow.audio-lfo-knobs-test 'tolglow.audio-lfo-test 'tolglow.integrations.patch-test 'tolglow.studio.stem-routing-host-test 'tolglow.studio.observation-stream-test) (let [result (apply clojure.test/run-tests '[tolglow.audio-lfo-knobs-test tolglow.audio-lfo-test tolglow.integrations.patch-test tolglow.studio.stem-routing-host-test tolglow.studio.observation-stream-test])] (shutdown-agents) (System/exit (if (clojure.test/successful? result) 0 1)))" 2>&1 | tee "$out/merged.log"
  flock -u 8
}
