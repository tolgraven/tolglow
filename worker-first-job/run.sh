#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
app=$(cd "${TOLGLOW_REPO:?Set TOLGLOW_REPO to a Tolglow clone}" && pwd)
fork=$(cd "${AFTERGLOW_REPO:?Set AFTERGLOW_REPO to an Afterglow clone}" && pwd)
evidence=$(cd "${TOLGLOW_EVIDENCE_REPO:-$app}" && pwd)
kit_rev=aa01b3f1aa9d04b677cc9aaf88a383e42331154c
base=2b0dbd45d3a52b8569ad0d9e6fb746122eb3946c
guard=2950ad24ec00780a8f7cff36057b080910c923a8
yin=8c2698200af525b07de84ae9cda92b42d3c83fb3
paired_fork=b191f62a1a4f48bf97af9c85d461fa2254aa32e6
qa=6901c0808131b95a98b830dc3c56980b455f3d16
recipe=1298e9a4c31ae19416ea4f7ed0e1f8203dc5baf5
trace=57d9f5b1633e3e3e62e77249ba163414bca3ce75
mode=${1:?Use smoke or measure}
case "$mode" in smoke|measure) ;; *) exit 2 ;; esac
out=${CROSSOVER_OUT:-$here}
if [[ "$mode" == measure ]]; then
  mkdir -p "$out"
  for file in ordinal-1.jsonl ordinal-2.jsonl; do
    if [[ -e "$out/$file" ]]; then
      printf 'Choose a fresh CROSSOVER_OUT directory. %s already exists.\n' "$out/$file" >&2
      exit 2
    fi
  done
fi
scratch_parent=$(cd "${CROSSOVER_TMPDIR:-${TMPDIR:-/tmp}}" && pwd)
scratch=$(mktemp -d "$scratch_parent/tol912-first-job.XXXXXX")
trap 'rm -rf "$scratch"' EXIT
mkdir -p "$scratch"/{fork,qa/tolglow/qa,kit/worker-crossover,jfr-repository}

checksum() {
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$@"
  else
    shasum -a 256 "$@"
  fi
}
printf 'Tolglow base %s\nGuard %s\nYIN %s\nAfterglow %s\nQA %s\nIntegration %s\nTiming overlay %s\nInputs %s\n' \
  "$base" "$guard" "$yin" "$paired_fork" "$qa" "$recipe" "$trace" "$kit_rev" >&2
git -C "$app" archive "$base" src resources project.clj dev/tolglow/build_manifest.clj | tar -xf - -C "$scratch"
git -C "$fork" archive "$paired_fork" src resources project.clj | tar -xf - -C "$scratch/fork"
git -C "$app" show "$qa:dev/tolglow/qa/audio_lfo.clj" > "$scratch/qa/tolglow/qa/audio_lfo.clj"
git -C "$app" show "$guard:src/tolglow/audio/shape.clj" > "$scratch/src/tolglow/audio/shape.clj"
git -C "$app" show "$recipe:generation-on-guard.patch" | (cd "$scratch" && git apply)
git -C "$app" diff "$yin^" "$yin" -- src/tolglow/audio/shape.clj | (cd "$scratch" && git apply)
git -C "$app" show "$recipe:difference-kernel.patch" | (cd "$scratch" && git apply)
(cd "$scratch" && checksum src/tolglow/audio/shape.clj src/tolglow/audio/shape_worker.clj qa/tolglow/qa/audio_lfo.clj) >&2
# The timing overlay changes only the extracted worker. QA keeps its stock source.
git -C "$app" show "$trace:worker-stages.patch" | (cd "$scratch" && git apply --include=src/tolglow/audio/shape_worker.clj)
(cd "$scratch" && checksum src/tolglow/audio/shape_worker.clj) >&2
(cd "$scratch" && git apply "$here/diagnostic-order.patch")
(cd "$scratch" && checksum src/tolglow/audio/shape_worker.clj) >&2
for file in probe.clj worker-crossover/crossover.clj worker-crossover/short-1.jsonl; do
  git -C "$evidence" show "$kit_rev:$file" > "$scratch/kit/$file"
done
# Load only the published fixture preparation and bitwise extraction helpers.
sed '/^(defn assert-state!/,$d' "$scratch/kit/probe.clj" > "$scratch/prepared.clj"
sed '/^(defn summarize-batch /,$d' "$scratch/kit/worker-crossover/crossover.clj" > "$scratch/crossover-support.clj"
git -C "$app" archive "$yin" test/tolglow/audio/shape_test.clj | tar -xf - -C "$scratch"
if [[ -n "${JAR_CLASSPATH:-}" ]]; then
  jars=$JAR_CLASSPATH
else
  lein_args=(classpath)
  if [[ "${LEIN_OFFLINE:-0}" == 1 ]]; then lein_args=(-o classpath); fi
  full_cp=$(cd "$scratch" && AFTERGLOW_ROOT="$scratch/fork" "${LEIN_BIN:-lein}" "${lein_args[@]}")
  jars=$(printf '%s\n' "$full_cp" | tail -n 1 | tr ':' '\n' | awk '/[.]jar$/ { printf "%s:", $0 }')
fi
if [[ -z "$jars" ]]; then
  printf '%s\n' 'Lein did not return dependency JARs. Set JAR_CLASSPATH or check Lein configuration.' >&2
  exit 2
fi
cp="$scratch/qa:$scratch/src:$scratch/src/shared:$scratch/resources:$scratch/fork/src:$scratch/fork/resources:$scratch/test:${jars%:}"
run() {
  "${JAVA_BIN:-java}" -Xms768m -Xmx768m -XX:ActiveProcessorCount=2 -Djava.awt.headless=true \
    -Dclojure.main.report=stderr "-Djava.io.tmpdir=$scratch" "-XX:FlightRecorderOptions=repository=$scratch/jfr-repository" \
    -cp "$cp" clojure.main "$here/ordinal.clj" "$scratch" "$@"
}
if [[ -n "${CROSSOVER_LOCK:-}" ]]; then
  exec 9>"$CROSSOVER_LOCK"
  flock 9
fi
case "$mode" in
  smoke) run smoke ;;
  measure)
    run ordinal-1 > "$out/ordinal-1.jsonl"
    run ordinal-2 > "$out/ordinal-2.jsonl"
    ;;
esac
