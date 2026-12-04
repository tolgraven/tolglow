#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
app=$(cd "${TOLGLOW_REPO:?Set the Tolglow checkout}" && pwd)
fork=$(cd "${AFTERGLOW_REPO:?Set the Afterglow checkout}" && pwd)
jars=${JAR_CLASSPATH:?Set the paired JVM dependency classpath}
baseline=9bbd80749bde3b0dec2f04cbfd94f1df380ecbc3
candidate=b630fe20995fcadb8fa49918cb48244c566def28
paired_fork=dde534b4618eab0747e04ef53177df9b087c9127
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tol1189-frozen.XXXXXX")
trap 'rm -rf "$scratch"' EXIT
mkdir -p "$scratch"/{app,baseline,fork}
git -C "$app" archive "$candidate" src resources | tar -x -C "$scratch/app"
git -C "$fork" archive "$paired_fork" src resources | tar -x -C "$scratch/fork"
git -C "$app" show "$candidate:test/tolglow/agent_retarget_rate_test.clj" > "$scratch/owner-fixture.clj"
# The diff between these pins has exactly three production source paths.
expected=$'src/tolglow/knob_presets.clj\nsrc/tolglow/knobs.clj\nsrc/tolglow/show.clj'
actual=$(git -C "$app" diff --name-only "$baseline" "$candidate" -- src)
[[ "$expected" == "$actual" ]]
git -C "$app" archive "$baseline" src/tolglow/knob_presets.clj src/tolglow/knobs.clj src/tolglow/show.clj | tar -x -C "$scratch/baseline"
printf 'baseline %s\ncandidate %s\nAfterglow %s\n' "$baseline" "$candidate" "$paired_fork" >&2
run() {
  local side=$1 mode=$2 cp
  shift 2
  cp="$scratch/app/src:$scratch/app/src/shared:$scratch/app/resources:$scratch/fork/src:$scratch/fork/resources:${jars%:}"
  if [[ "$side" == baseline ]]; then cp="$scratch/baseline/src:$cp"; fi
  "${JAVA_BIN:-java}" -XX:ActiveProcessorCount=2 -XX:+UseSerialGC -Xms768m -Xmx768m \
    -Djava.awt.headless=true -Dclojure.main.report=stderr "-Djava.io.tmpdir=$scratch" \
    -cp "$cp" clojure.main "$here/frozen.clj" "$mode" "$side" "$scratch/owner-fixture.clj" "$@"
}
if [[ -n "${REPLAY_LOCK:-}" ]]; then exec 9>"$REPLAY_LOCK"; flock 9; fi
run baseline parity "$here/baseline-related.edn" > "$here/baseline-frames.edn"
run candidate parity "$here/candidate-related.edn" > "$here/candidate-frames.edn"
cmp "$here/baseline-frames.edn" "$here/candidate-frames.edn"
[[ "${1:-}" == measure ]] || exit 0
run baseline measure > "$here/baseline-1.edn"
run candidate measure > "$here/candidate-1.edn"
run candidate measure > "$here/candidate-2.edn"
run baseline measure > "$here/baseline-2.edn"
