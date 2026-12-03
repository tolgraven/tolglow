#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
tolglow_repo=$(cd "${1:?Usage: bash run.sh TOLGLOW_REPOSITORY AFTERGLOW_REPOSITORY}" && pwd)
afterglow_repo=$(cd "${2:?Usage: bash run.sh TOLGLOW_REPOSITORY AFTERGLOW_REPOSITORY}" && pwd)
proof_dir=$(mktemp -d "${TMPDIR:-/tmp}/tolglow-884-forecast-proof.XXXXXX")
trap 'rm -rf -- "$proof_dir"' EXIT
mkdir -p "$proof_dir/tolglow" "$proof_dir/afterglow" "$proof_dir/tmp" "$proof_dir/cache" "$proof_dir/home"
ref=3097d6e878a736c8b1875bdba10496682c882f04
pair=b191f62a1a4f48bf97af9c85d461fa2254aa32e6
printf 'Tolglow %s\nAfterglow %s\n' "$ref" "$pair"
git -C "$tolglow_repo" archive "$ref" project.clj dev/tolglow/build_manifest.clj src resources | tar -xf - -C "$proof_dir/tolglow"
git -C "$afterglow_repo" archive "$pair" project.clj src resources | tar -xf - -C "$proof_dir/afterglow"
if [[ -n ${TOLGLOW_CLASSPATH_FILE:-} ]]; then
  resolved=$(cat "$TOLGLOW_CLASSPATH_FILE")
else
  resolved=$(cd "$proof_dir/tolglow" && AFTERGLOW_ROOT="$proof_dir/afterglow" lein classpath)
fi
jars=$(printf '%s\n' "$resolved" | tr ':' '\n' | awk '/[.]jar$/ { printf "%s:", $0 }')
if [[ -z $jars ]]; then
  printf 'The resolved Leiningen classpath contains no dependency jars.\n' >&2
  exit 1
fi
classpath="$proof_dir/tolglow/src:$proof_dir/tolglow/src/shared:$proof_dir/tolglow/resources:$proof_dir/afterglow/src:$proof_dir/afterglow/resources:$jars"
cd "$proof_dir/tolglow"
XDG_CACHE_HOME="$proof_dir/cache" java -Djava.io.tmpdir="$proof_dir/tmp" -Duser.home="$proof_dir/home" \
  -Djava.awt.headless=true -XX:+UseSerialGC -XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 -Xmx640m \
  -cp "$classpath" clojure.main "$here/forecast_purity_repl_test.clj"
