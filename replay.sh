#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 2 ]]; then
  echo 'Usage: replay.sh /path/to/tolglow /path/to/afterglow' >&2
  exit 2
fi
project=$(cd "$1" && pwd)
companion=$(cd "$2" && pwd)
here=$(cd "$(dirname "$0")" && pwd)
commit=${TOL872_TOLGLOW:-ac469eb9dd39b554213f511a6b3659e406308f93}
fork=baf6c3687ebb41400236971a99435c530fb2a937
scratch=$(mktemp -d "${TMPDIR:-/tmp}/charted-share.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch/project" "$scratch/afterglow"
git -C "$project" archive "$commit" project.clj src resources test dev | tar -xf - -C "$scratch/project"
git -C "$companion" archive "$fork" src resources test project.clj | tar -xf - -C "$scratch/afterglow"
export AFTERGLOW_ROOT="$scratch/afterglow"
result="${TOL872_RESULT:-$PWD/charted-run.edn}"
if [[ $result != /* ]]; then result="$PWD/$result"; fi
cd "$scratch/project"
printf 'Tolglow %s\nAfterglow %s\n' "$commit" "$fork"
java -version
lein update-in :jvm-opts conj '"-XX:-UseZGC"' -- \
  update-in :test-paths conj "\"$AFTERGLOW_ROOT/test\"" -- \
  run -m clojure.main "$here/charted.clj" "$result"
