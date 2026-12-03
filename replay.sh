#!/usr/bin/env bash
set -euo pipefail

if [[ $# -lt 2 || $# -gt 3 || ( $# -eq 3 && $3 != --verify && $3 != --reuse && $3 != --reuse-unrestricted && $3 != --naut && $3 != --naut-smoke ) ]]; then
  printf 'Usage: %s <Tolglow checkout> <Afterglow checkout> [--verify|--reuse|--reuse-unrestricted|--naut|--naut-smoke]\n' "$0" >&2
  exit 2
fi

evidence=$(cd -- "$(dirname -- "$0")" && pwd)
tolglow=$(cd -- "$1" && pwd)
afterglow=$(cd -- "$2" && pwd)
master=437b190de2dc99be34e1ca08b6ff1b6ef423fc91
preparation=4416ca0063fae640e8730d7d3017e634a8ae5bf4
pair=8c4cb0646dbf185c70d39b3b1cd267f87eb602e9
expected_tree=81bf8ff5e1848ea22ebaaca98434c5dda24e0725
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tolglow-918-model.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT

hash256() {
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$@"
  else
    shasum -a 256 "$@"
  fi
}
(cd "$evidence" && hash256 -c SHA256SUMS)
git -C "$afterglow" cat-file -e "$pair^{commit}"
if git -C "$tolglow" merge-tree --write-tree "$master" "$preparation" > "$scratch/merge-tree"; then
  tree=$(sed -n '1p' "$scratch/merge-tree")
else
  [[ $(awk '/CONFLICT/ {n++} END {print n+0}' "$scratch/merge-tree") == 1 ]]
  grep -Fxq 'CONFLICT (content): Merge conflict in dev/tolglow/test_runner.clj' "$scratch/merge-tree"
  tree=$(sed -n '1p' "$scratch/merge-tree")
  git -C "$tolglow" show "$master:dev/tolglow/test_runner.clj" |
    sed 's/tolglow.launch-admission-test tolglow.studio.web-test/tolglow.launch-admission-test tolglow.launch-prep-test tolglow.studio.web-test/' > "$scratch/test_runner.clj"
  [[ $(grep -c 'tolglow.launch-prep-test' "$scratch/test_runner.clj") == 1 ]]
  export GIT_INDEX_FILE="$scratch/preparation.index"
  git -C "$tolglow" read-tree "$tree"
  blob=$(git -C "$tolglow" hash-object -w "$scratch/test_runner.clj")
  git -C "$tolglow" update-index --cacheinfo "100644,$blob,dev/tolglow/test_runner.clj"
  tree=$(git -C "$tolglow" write-tree)
  unset GIT_INDEX_FILE
fi
[[ "$tree" == "$expected_tree" ]]

model_path=src/afterglow/control/model.clj
mkdir -p "$scratch/variant/$(dirname -- "$model_path")"
git -C "$afterglow" show "$pair:$model_path" > "$scratch/variant/$model_path"
(cd "$scratch/variant" && git apply --whitespace=error "$evidence/launch-variant.patch")
export TOLGLOW_918_LAUNCH_VARIANT="$scratch/launch-variant.clj"
python3 - "$scratch/variant/$model_path" "$TOLGLOW_918_LAUNCH_VARIANT" <<'PY'
from pathlib import Path
import sys

model = Path(sys.argv[1]).read_text()
start = model.index("(defn- launch-instance ")
end = model.index("\n(defn-", start)
Path(sys.argv[2]).write_text(model[start:end].strip() + "\n")
PY
[[ $(hash256 "$TOLGLOW_918_LAUNCH_VARIANT" | cut -d ' ' -f 1) == "$(cat "$evidence/variant-sha256.txt")" ]]
printf 'Verified prepared tree %s and launch variant against Afterglow %s\n' "$tree" "$pair"
[[ ${3:-} != --verify ]] || exit 0

maven_root=${TOLGLOW_918_MAVEN_CACHE:?Set TOLGLOW_918_MAVEN_CACHE to a Maven cache containing maven-classpath.txt}
maven_root=$(cd -- "$maven_root" && pwd)
jars=()
while IFS= read -r jar; do
  [[ -f "$maven_root/$jar" ]] || { printf 'Missing Maven dependency %s\n' "$jar" >&2; exit 1; }
  jars+=("$maven_root/$jar")
done < "$evidence/maven-classpath.txt"
jar_classpath=$(IFS=:; printf '%s' "${jars[*]}")
export AFTERGLOW_ROOT="$scratch/afterglow"
export XDG_CACHE_HOME="$scratch/cache"
checkout="$scratch/tolglow"
mkdir -p "$AFTERGLOW_ROOT" "$XDG_CACHE_HOME" "$checkout"
git -C "$afterglow" archive "$pair" src resources | tar -xf - -C "$AFTERGLOW_ROOT"
git -C "$tolglow" archive "$tree" src/tolglow src/shared project.clj dev/tolglow test/tolglow \
  resources/gpu resources/tolglow resources/tolglow.edn resources/devices | tar -xf - -C "$checkout"
classpath="$checkout/test:$checkout/dev:$checkout/src:$checkout/src/shared:$AFTERGLOW_ROOT/src:$checkout/resources:$AFTERGLOW_ROOT/resources:$jar_classpath"
cd "$checkout"
harness_arg=
case "${3:-}" in
  --naut) harnesses=(reuse/naut-launch.clj); harness_arg=naut ;;
  --naut-smoke) harnesses=(reuse/naut-launch.clj); harness_arg=smoke ;;
  --reuse) harnesses=(reuse/prefix-launch.clj) ;;
  --reuse-unrestricted) harnesses=(reuse/common-launch.clj reuse/mixed-launch.clj reuse/owner-launch.clj) ;;
  *) harnesses=(inner.clj model-persistence-ab.clj) ;;
esac
for harness in "${harnesses[@]}"; do
  arguments=("$evidence/$harness")
  if [[ -n "$harness_arg" ]]; then arguments+=("$harness_arg"); fi
  "${TOLGLOW_918_JAVA:-java}" -Djava.io.tmpdir="$XDG_CACHE_HOME" -Djava.awt.headless=true \
    -XX:ActiveProcessorCount=1 -Xms512m -Xmx2g -XX:+UseG1GC -cp "$classpath" clojure.main "${arguments[@]}"
done
