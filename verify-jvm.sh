#!/usr/bin/env bash
set -euo pipefail
repo=/workspace/worktrees/tolglow-850-hypothetical-look
evidence=/workspace/artifacts/tolglow-850-hypothetical-look
revision=${1:-HEAD}
label=${2:-exact}
pin=36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924
stage=$(mktemp -d /dev/shm/tolglow-850-preview-jvm.XXXXXX)
trap 'rm -rf -- "$stage"' EXIT
mkdir -p "$stage"/{afterglow,tolglow,home,tmp,cache}
git -C "$repo" archive "$revision" src test dev docs resources native bin | tar -xf - -C "$stage/tolglow"
git -C /workspace/afterglow archive "$pin" src resources project.clj | tar -xf - -C "$stage/afterglow"
jars=$(tr ':' '\n' < /tmp/tolglow-387-producer-stage-receipts/classpath.txt | awk '/[.]jar$/ { printf "%s:", $0 }')
export XDG_CACHE_HOME="$stage/cache"
classpath="src:src/shared:resources:test:dev:$stage/afterglow/src:$stage/afterglow/resources:$jars"
jvm=(java -XX:+UseSerialGC -XX:ActiveProcessorCount=2 -XX:TieredStopAtLevel=1 -Xmx1000m -Djava.awt.headless=true "-Duser.home=$stage/home" "-Djava.io.tmpdir=$stage/tmp" -cp "$classpath" clojure.main)
cd "$stage/tolglow"
{
  printf 'Tolglow %s\nAfterglow %s\n' "$(git -C "$repo" rev-parse "$revision")" "$pin"
  java -version
  flock -w 900 -o /tmp/tolglow-dec03-owner-tests.lock "${jvm[@]}" -e '
    (require (quote [clojure.test :as t])
             (quote tolglow.automation.prediction-test)
             (quote tolglow.show.look-test)
             (quote tolglow.agent-observation-test)
             (quote tolglow.lighting-activity-test)
             (quote tolglow.lighting-budget-bound-test)
             (quote tolglow.integrations.agent-test)
             (quote tolglow.agent-log-test))
    (let [{:keys [fail error]} (t/run-tests (quote tolglow.automation.prediction-test)
                                           (quote tolglow.show.look-test)
                                           (quote tolglow.agent-observation-test)
                                           (quote tolglow.lighting-activity-test)
                                           (quote tolglow.lighting-budget-bound-test)
                                           (quote tolglow.integrations.agent-test)
                                           (quote tolglow.agent-log-test))]
      (shutdown-agents)
      (System/exit (if (zero? (+ fail error)) 0 1)))'
} > "$evidence/$label-jvm.log" 2>&1
if [[ "$label" == exact ]]; then
  (cd "$repo"; "${jvm[@]}" -m definition-spacing) > "$evidence/definition-spacing.log" 2>&1
fi
