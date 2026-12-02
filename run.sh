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
    tolglow_pin=8900db2658ed38e74eff16e412ebec9c032a1120
    afterglow_pin=c1e1e216f964eb74882ae6bc77d393f8455c13a9
    ;;
  repaired)
    tolglow_pin=73d8748ee0cd8c910e83a274ad56fdaba5e916f6
    afterglow_pin=b80b3452fd36fa34712bffc4abcf3521f6c6c5ee
    ;;
  *)
    echo 'Choose archived or repaired.' >&2
    exit 2
    ;;
esac
work=$(mktemp -d "${TMPDIR:-/tmp}/tol938-evidence.XXXXXX")
trap 'rm -rf -- "$work"' EXIT
mkdir -p "$work/tolglow" "$work/afterglow" "$work/cache"

git -C "$tolglow_repo" archive "$tolglow_pin" \
  project.clj src/tolglow src/shared dev/tolglow/build_manifest.clj test/tolglow/launch_prep_test.clj \
  resources/gpu resources/tolglow resources/tolglow.edn resources/devices |
  tar -xf - -C "$work/tolglow"
git -C "$afterglow_repo" archive "$afterglow_pin" project.clj src/afterglow resources |
  tar -xf - -C "$work/afterglow"

export AFTERGLOW_ROOT="$work/afterglow"
export XDG_CACHE_HOME="$work/cache"
cd "$work/tolglow"

if [[ -n ${TOL938_CLASSPATH_TEMPLATE:-} ]]; then
  classpath=$(sed -e "s@{tolglow}@$work/tolglow@g" -e "s@{afterglow}@$AFTERGLOW_ROOT@g" "$TOL938_CLASSPATH_TEMPLATE")
else
  classpath=$("${LEIN:-lein}" -o classpath)
fi
java -Xms128m -Xmx768m -Djava.awt.headless=true -cp "$classpath" clojure.main "$evidence_dir/replay.clj" "$mode" "$tolglow_pin" "$afterglow_pin"
