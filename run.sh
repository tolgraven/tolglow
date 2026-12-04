#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
app=$(cd "${TOLGLOW_REPO:?Set the Tolglow checkout}" && pwd)
fork=$(cd "${AFTERGLOW_REPO:?Set the Afterglow checkout}" && pwd)
evidence=$(cd "${TOLGLOW_EVIDENCE_REPO:-$app}" && pwd)
jars=${JAR_CLASSPATH:?Set the colon-separated JVM dependency jars}
base=2b0dbd45d3a52b8569ad0d9e6fb746122eb3946c
guard=2950ad24ec00780a8f7cff36057b080910c923a8
yin=8c2698200af525b07de84ae9cda92b42d3c83fb3
fork_rev=b191f62a1a4f48bf97af9c85d461fa2254aa32e6
qa=6901c0808131b95a98b830dc3c56980b455f3d16
integration=1298e9a4c31ae19416ea4f7ed0e1f8203dc5baf5
resample=191dc0953979155bd90a770bb156be7a91e18212
old_diagnostics=c65ebfd80aaea6b602db9565dd1c98bbf591d56c
scratch_parent=$(cd "${TMPDIR:-/tmp}" && pwd)
scratch=$(mktemp -d "$scratch_parent/tol912-refine.XXXXXX")
trap 'rm -rf "$scratch"' EXIT
mkdir -p "$scratch"/{src/afterglow,src/candidate,test/candidate}
checksum() {
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$@"
  else
    shasum -a 256 "$@"
  fi
}
git -C "$app" archive "$base" src/tolglow/audio/shape_worker.clj src/tolglow/audio/fixtures.clj | tar -x -C "$scratch"
git -C "$app" archive "$yin" test/tolglow/audio/shape_test.clj | tar -x -C "$scratch"
git -C "$fork" show "$fork_rev:src/afterglow/time.clj" > "$scratch/src/afterglow/time.clj"
git -C "$app" show "$guard:src/tolglow/audio/shape.clj" > "$scratch/src/tolglow/audio/shape.clj"
for patch in generation-on-guard.patch difference-kernel.patch; do
  git -C "$app" show "$integration:$patch" | (cd "$scratch" && git apply)
done
git -C "$app" diff "$yin^" "$yin" -- src/tolglow/audio/shape.clj | (cd "$scratch" && git apply)
git -C "$evidence" show "$resample:shape-resampling.patch" | (cd "$scratch" && git apply)
cp "$scratch/src/tolglow/audio/shape.clj" "$scratch/ref-before.clj"
(cd "$scratch" && git apply "$here/candidate.patch")
sed 's/^(ns tolglow.audio.shape$/(ns candidate.shape/' "$scratch/src/tolglow/audio/shape.clj" > "$scratch/src/candidate/shape.clj"
mv "$scratch/ref-before.clj" "$scratch/src/tolglow/audio/shape.clj"
sed \
    -e 's/^(ns tolglow.audio.shape-test$/(ns candidate.shape-test/' \
    -e 's/\[tolglow.audio.shape :as shape\]/[candidate.shape :as shape]/' \
    "$scratch/test/tolglow/audio/shape_test.clj" > "$scratch/test/candidate/shape_test.clj"
git -C "$app" show "$qa:dev/tolglow/qa/audio_lfo.clj" > "$scratch/qa.clj"
git -C "$evidence" show "$resample:probe.clj" > "$scratch/published.clj"
git -C "$app" show "$old_diagnostics:probe.clj" > "$scratch/standalone.clj"
(cd "$scratch" && checksum src/tolglow/audio/shape.clj src/tolglow/audio/shape_worker.clj src/tolglow/audio/fixtures.clj src/candidate/shape.clj src/afterglow/time.clj) >&2
run() {
  "${JAVA_BIN:-java}" -Xms512m -Xmx512m -XX:ActiveProcessorCount=2 -Dclojure.main.report=stderr \
    "-Djava.io.tmpdir=$scratch" -cp "$scratch/src:$scratch/test:${jars%:}" clojure.main "$here/refine.clj" "$scratch" "$1"
}
if [[ -n "${REPLAY_LOCK:-}" ]]; then exec 9>"$REPLAY_LOCK"; flock 9; fi
case "${1:?Use verify or measure}" in
  verify) run verify ;;
  measure) run one; run two ;;
  *) exit 2 ;;
esac
