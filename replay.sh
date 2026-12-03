#!/usr/bin/env bash
set -euo pipefail

if [[ $# -lt 2 || $# -gt 3 || ( $# -eq 3 && $3 != --verify ) ]]; then
  printf 'Usage: %s <Tolglow checkout> <Afterglow checkout> [--verify]\n' "$0" >&2
  exit 2
fi

evidence=$(cd -- "$(dirname -- "$0")" && pwd)
tolglow=$(cd -- "$1" && pwd)
afterglow=$(cd -- "$2" && pwd)
master=808c904d9cb3ae1aae93e1b9d06a68ebda90fa97
prep=4416ca0063fae640e8730d7d3017e634a8ae5bf4
pair=8c4cb0646dbf185c70d39b3b1cd267f87eb602e9
candidate=0883a341fec58ebf7be029ae5cd19b07d33832b0
expected_tree=bda8a5eb7f0925c521bb2ede56f88926d70a98da
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tolglow-918-replay.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT

(cd "$evidence" && sha256sum -c SHA256SUMS)
git -C "$tolglow" cat-file -e "$candidate^{commit}"
git -C "$afterglow" cat-file -e "$pair^{commit}"
if git -C "$tolglow" merge-tree --write-tree "$master" "$prep" > "$scratch/merge-tree"; then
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

path=src/tolglow/spatial/targets.clj
[[ $(git -C "$tolglow" diff --name-only "$master" "$candidate") == "$path" ]]
git -C "$tolglow" show "$master:$path" > "$scratch/before.clj"
git -C "$tolglow" show "$candidate:$path" > "$scratch/after.clj"
python3 - "$evidence" "$scratch" <<'PY'
import sys
from pathlib import Path

evidence, scratch = map(Path, sys.argv[1:])
before = (scratch / 'before.clj').read_text()
after = (scratch / 'after.clj').read_text()
variant = (evidence / 'target-usage-candidate.clj').read_text()
start = before.index('(defn remember [')
end = before.index('(defn- output-attributes', start)
assert before[:start] + variant + '\n' + before[end:] == after
PY
printf 'Verified prepared tree %s and candidate %s\n' "$tree" "$candidate"
[[ ${3:-} != --verify ]] || exit 0

maven_root=${PICKER_MAVEN_CACHE:?Set PICKER_MAVEN_CACHE to a Maven cache containing maven-classpath.txt}
maven_root=$(cd -- "$maven_root" && pwd)
jars=()
while IFS= read -r jar; do
  [[ -f "$maven_root/$jar" ]] || { printf 'Missing Maven dependency %s\n' "$jar" >&2; exit 1; }
  jars+=("$maven_root/$jar")
done < "$evidence/maven-classpath.txt"
jar_classpath=$(IFS=:; printf '%s' "${jars[*]}")
export AFTERGLOW_ROOT="$scratch/afterglow"
mkdir -p "$AFTERGLOW_ROOT"
git -C "$afterglow" archive "$pair" src resources | tar -xf - -C "$AFTERGLOW_ROOT"

for arm in prepared master; do
  if [[ "$arm" == prepared ]]; then
    revision=$tree
  else
    revision=$master
  fi
  checkout="$scratch/$arm"
  export XDG_CACHE_HOME="$scratch/$arm-cache"
  mkdir -p "$checkout" "$XDG_CACHE_HOME"
  git -C "$tolglow" archive "$revision" src/tolglow src/shared project.clj dev/tolglow test/tolglow \
    resources/gpu resources/tolglow resources/tolglow.edn resources/devices | tar -xf - -C "$checkout"
  classpath="$checkout/test:$checkout/dev:$checkout/src:$checkout/src/shared:$AFTERGLOW_ROOT/src:$checkout/resources:$AFTERGLOW_ROOT/resources:$jar_classpath"
  printf 'Replaying %s Tolglow %s with Afterglow %s\n' "$arm" "$revision" "$pair"
  (cd "$checkout" && java -Djava.io.tmpdir="$XDG_CACHE_HOME" -Djava.awt.headless=true \
    -XX:ActiveProcessorCount=1 -Xms512m -Xmx2g -XX:+UseG1GC -cp "$classpath" clojure.main \
    "$evidence/target-usage-final.clj" qualify 4)
done
