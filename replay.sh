#!/usr/bin/env bash
set -euo pipefail

case ${3:-both} in
  --verify|head|merge|both) selection=${3:-both} ;;
  *) printf 'Choose --verify, head, merge or both.\n' >&2; exit 2 ;;
esac
if [[ $# -lt 2 || $# -gt 3 ]]; then
  printf 'Usage: %s <Tolglow checkout> <Afterglow checkout> [--verify|head|merge|both]\n' "$0" >&2
  exit 2
fi

evidence=$(cd -- "$(dirname -- "$0")" && pwd)
tolglow=$(cd -- "$1" && pwd)
afterglow=$(cd -- "$2" && pwd)
head=d77862eaf1cbe461f7eda11ad7d19476f132b4f8
head_tree=a6b7289d531a5e01eef2859798bb90f36211965d
base=808c904d9cb3ae1aae93e1b9d06a68ebda90fa97
expected_merge_tree=80354af882071dd05a9d23db8abc981f255683a8
pair=0258712873bd04bc8aeced2a44b0ad29095fee27

(cd "$evidence" && sha256sum -c SHA256SUMS)
[[ $(git -C "$tolglow" rev-parse "$head^{tree}") == "$head_tree" ]]
git -C "$afterglow" cat-file -e "$pair^{commit}"
merge_tree=$(git -C "$tolglow" merge-tree --write-tree "$base" "$head")
[[ "$merge_tree" == "$expected_merge_tree" ]]
printf 'Verified Tolglow head %s, prospective merge tree %s and Afterglow %s\n' "$head" "$merge_tree" "$pair"
[[ "$selection" != --verify ]] || exit 0

maven_root=${PUSH_RETUNE_MAVEN_CACHE:?Set PUSH_RETUNE_MAVEN_CACHE to a Maven cache containing maven-classpath.txt}
maven_root=$(cd -- "$maven_root" && pwd)
jars=()
while IFS= read -r jar; do
  [[ -f "$maven_root/$jar" ]] || { printf 'Missing Maven dependency %s\n' "$jar" >&2; exit 1; }
  jars+=("$maven_root/$jar")
done < "$evidence/maven-classpath.txt"
jar_classpath=$(IFS=:; printf '%s' "${jars[*]}")
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tolglow-1028-replay.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
export AFTERGLOW_ROOT="$scratch/afterglow"
mkdir -p "$AFTERGLOW_ROOT"
git -C "$afterglow" archive "$pair" src resources | tar -xf - -C "$AFTERGLOW_ROOT"

for lane in head merge; do
  [[ "$selection" == both || "$selection" == "$lane" ]] || continue
  revision=$head
  [[ "$lane" != merge ]] || revision=$merge_tree
  checkout="$scratch/$lane"
  export XDG_CACHE_HOME="$scratch/$lane-cache"
  mkdir -p "$checkout" "$XDG_CACHE_HOME"
  git -C "$tolglow" archive "$revision" src/tolglow src/shared project.clj dev/tolglow test/tolglow \
    resources/gpu resources/tolglow resources/tolglow.edn resources/devices | tar -xf - -C "$checkout"
  classpath="$checkout/test:$checkout/dev:$checkout/src:$checkout/src/shared:$AFTERGLOW_ROOT/src:$checkout/resources:$AFTERGLOW_ROOT/resources:$jar_classpath"
  printf 'Tolglow %s tree %s\nAfterglow %s\n' "$revision" "$(git -C "$tolglow" rev-parse "$revision^{tree}")" "$pair"
  (cd "$checkout" && java -Djava.io.tmpdir="$XDG_CACHE_HOME" -Djava.awt.headless=true \
    -XX:ActiveProcessorCount=1 -Xms512m -Xmx2g -XX:+UseG1GC -cp "$classpath" clojure.main "$evidence/grid-retune.clj")
done
