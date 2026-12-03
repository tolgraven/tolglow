#!/usr/bin/env bash
set -euo pipefail

usage() {
  cat <<'HELP'
Usage:
  run.sh deadline master|integrated natural|injected [natural|injected ...]
  run.sh batch natural|control [natural|control ...]

Requires JDK 21, Git 2.38+ and Leiningen 2.13.1+. Runs offline show fixtures
with capture sinks. Git and Maven access are needed to prepare the sources.
Set TOLGLOW_1016_JFR_FILE to a new absolute path to retain a batch JFR locally.
HELP
}

fail() { printf '%s\n' "$*" >&2; exit 64; }

if [[ $# -eq 1 && ( $1 == -h || $1 == --help ) ]]; then
  usage
  exit 0
fi
[[ $# -ge 2 ]] || { usage >&2; exit 64; }

readonly integration_left=598206f517216caeeea8c8e5e5ae549afdc6a3a9
readonly integration_right=1e39c27bd81701742537190b7d6151d838c064f0
readonly integration_tree=509fe0322a139a49c24d7454927d1b3d9914277c
readonly master=046b3e47b697bb54be887858235069206c6fd6c1
readonly retarget=2b0203237768854fc12a4d12c797fc01e69cefc2
readonly afterglow=b80b3452fd36fa34712bffc4abcf3521f6c6c5ee

lane=$1
shift
case "$lane" in
  deadline)
    source=$1
    shift
    [[ $source == master || $source == integrated ]] || fail "Unknown deadline source: $source"
    [[ $# -gt 0 ]] || fail 'Choose at least one deadline mode.'
    for mode; do
      [[ $mode == natural || $mode == injected ]] || fail "Unknown deadline mode: $mode"
    done
    probe=deadline.clj
    ;;
  batch)
    source=retarget
    for mode; do
      [[ $mode == natural || $mode == control ]] || fail "Unknown batch mode: $mode"
    done
    probe=batch-jfr.clj
    ;;
  *) fail "Unknown probe: $lane" ;;
esac

if [[ -n ${TOLGLOW_1016_JFR_FILE:-} ]]; then
  [[ $lane == batch && $TOLGLOW_1016_JFR_FILE == /* ]] || fail 'Use an absolute JFR output path in batch mode.'
  [[ ! -e $TOLGLOW_1016_JFR_FILE && ! -L $TOLGLOW_1016_JFR_FILE ]] || fail 'The JFR output path already exists.'
  [[ -d $(dirname "$TOLGLOW_1016_JFR_FILE") ]] || fail 'The JFR output directory does not exist.'
fi

java_cmd=${JAVA_CMD:-java}
for tool in git "$java_cmd" lein; do
  command -v "$tool" >/dev/null || fail "Missing command: $tool"
done
java_version=$("$java_cmd" -version 2>&1)
[[ $java_version == *'version "21.'* ]] || fail 'Select an installed JDK 21 before running this probe.'

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tolglow-1016.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
mkdir "$scratch/cache" "$scratch/java-tmp"
cp "$here/$probe" "$scratch/$probe"
export XDG_CACHE_HOME="$scratch/cache"
export AFTERGLOW_ROOT="$scratch/afterglow"

prepare_repository() {
  local directory=$1 url=$2
  shift 2
  git init --quiet "$directory"
  git -C "$directory" config core.autocrlf false
  git -C "$directory" remote add origin "$url"
  git -C "$directory" config remote.origin.promisor true
  git -C "$directory" config remote.origin.partialCloneFilter blob:none
  git -C "$directory" fetch --quiet --no-tags --no-recurse-submodules --filter=blob:none origin "$@"
}

sparse_checkout() {
  local directory=$1 commit=$2
  shift 2
  git -C "$directory" sparse-checkout set --no-cone -- "$@"
  git -C "$directory" -c advice.detachedHead=false checkout --quiet --detach "$commit"
}

tolglow="$scratch/tolglow"
tolglow_url=${TOLGLOW_1016_TOLGLOW_URL:-https://github.com/tolgraven/tolglow.git}
afterglow_url=${TOLGLOW_1016_AFTERGLOW_URL:-https://github.com/tolgraven/afterglow.git}
printf 'Preparing %s source and pinned Afterglow dependencies\n' "$source" >&2
if [[ $source == integrated ]]; then
  prepare_repository "$tolglow" "$tolglow_url" "$integration_left" "$integration_right"
  tree=$(git -C "$tolglow" merge-tree --write-tree "$integration_left" "$integration_right")
  [[ $tree == "$integration_tree" ]] || fail "Unexpected integrated tree: $tree"
  checkout=$(git -C "$tolglow" -c user.name='Offline replay' -c user.email='offline-replay@localhost' \
    commit-tree "$tree" -p "$integration_left" -p "$integration_right" -m 'Temporary offline replay snapshot')
  revision=$tree
else
  case "$source" in
    master) revision=$master ;;
    retarget) revision=$retarget ;;
  esac
  prepare_repository "$tolglow" "$tolglow_url" --depth=1 "$revision"
  checkout=$revision
fi
sparse_checkout "$tolglow" "$checkout" /project.clj /src/ /test/ /dev/ /resources/ /docs/research/native-agent/
prepare_repository "$AFTERGLOW_ROOT" "$afterglow_url" --depth=1 "$afterglow"
sparse_checkout "$AFTERGLOW_ROOT" "$afterglow" /project.clj /src/ /resources/

cd "$tolglow"
lein classpath "$scratch/classpath"
classpath=$(cat "$scratch/classpath")
[[ -n $classpath ]] || fail 'Leiningen returned an empty classpath.'
printf 'source=%s tolglow=%s afterglow=%s\n' "$source" "$revision" "$afterglow"
printf 'host=%s\n' "$(uname -sm)"
printf '%s\n' "$java_version"
"$java_cmd" -Djava.io.tmpdir="$scratch/java-tmp" -Djava.awt.headless=true -XX:TieredStopAtLevel=1 \
  -XX:ActiveProcessorCount=2 -Xms128m -Xmx1024m -cp "$classpath" clojure.main "$scratch/$probe" "$@"
