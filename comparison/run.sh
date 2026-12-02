#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 3 ]]; then
  echo 'Usage: bash run.sh archived|repaired /path/to/tolglow-git /path/to/afterglow-git' >&2
  exit 2
fi

evidence_dir=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
mode=$1
tolglow_repo=$(cd "$2" && pwd)
afterglow_repo=$(cd "$3" && pwd)
case "$mode" in
  archived)
    tolglow_pin=7f89bf8ab2e73d9157a0f2031597be35740c01e4
    afterglow_pin=c1e1e216f964eb74882ae6bc77d393f8455c13a9
    ;;
  repaired)
    tolglow_pin=3f7f61eeef1c8d514840bb11d4f7184bfc70b2fe
    afterglow_pin=b80b3452fd36fa34712bffc4abcf3521f6c6c5ee
    ;;
  *)
    echo 'Choose archived or repaired.' >&2
    exit 2
    ;;
esac
work=$(mktemp -d "${TMPDIR:-/tmp}/tol944-replay.XXXXXX")
trap 'rm -rf -- "$work"' EXIT
mkdir -p "$work/tolglow" "$work/afterglow" "$work/cache"

git -C "$tolglow_repo" archive "$tolglow_pin" \
  project.clj src/tolglow src/shared dev/tolglow/build_manifest.clj \
  resources/gpu resources/tolglow resources/tolglow.edn resources/devices |
  tar -xf - -C "$work/tolglow"
git -C "$afterglow_repo" archive "$afterglow_pin" project.clj src/afterglow resources |
  tar -xf - -C "$work/afterglow"

export AFTERGLOW_ROOT="$work/afterglow"
export XDG_CACHE_HOME="$work/cache"
cd "$work/tolglow"

classpath=$("${LEIN:-lein}" -o classpath)
java -Xms128m -Xmx768m -Djava.awt.headless=true -cp "$classpath" clojure.main "$evidence_dir/replay.clj" "$mode" "$tolglow_pin" "$afterglow_pin"
