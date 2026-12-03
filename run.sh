#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
tolglow_repo=$(cd "${1:?Usage: bash run.sh TOLGLOW_REPOSITORY AFTERGLOW_REPOSITORY [OUTPUT_DIRECTORY]}" && pwd)
afterglow_repo=$(cd "${2:?Usage: bash run.sh TOLGLOW_REPOSITORY AFTERGLOW_REPOSITORY [OUTPUT_DIRECTORY]}" && pwd)
mkdir -p "${3:-.}"
output=$(cd "${3:-.}" && pwd)
proof_dir=$(mktemp -d "${TMPDIR:-/tmp}/tolglow-850-capture.XXXXXX")
trap 'rm -rf -- "$proof_dir"' EXIT
mkdir -p "$proof_dir"/{baseline,candidate,afterglow,tmp,cache,home}
baseline=3097d6e878a736c8b1875bdba10496682c882f04
candidate=19b985cc6e6cc0c925662ac65b9fff8135ace8a8
afterglow=b191f62a1a4f48bf97af9c85d461fa2254aa32e6
printf 'Tolglow baseline %s\nTolglow candidate %s\nAfterglow %s\n' "$baseline" "$candidate" "$afterglow"
git -C "$tolglow_repo" archive "$baseline" project.clj dev/tolglow/build_manifest.clj src resources | tar -xf - -C "$proof_dir/baseline"
git -C "$tolglow_repo" archive "$candidate" project.clj dev/tolglow/build_manifest.clj src resources | tar -xf - -C "$proof_dir/candidate"
git -C "$afterglow_repo" archive "$afterglow" project.clj src resources | tar -xf - -C "$proof_dir/afterglow"
if [[ -n ${TOLGLOW_CLASSPATH_FILE:-} ]]; then
  resolved=$(cat "$TOLGLOW_CLASSPATH_FILE")
else
  resolved=$(cd "$proof_dir/candidate" && AFTERGLOW_ROOT="$proof_dir/afterglow" "${LEIN:-lein}" classpath)
fi
jars=$(printf '%s\n' "$resolved" | tr ':' '\n' | awk '/[.]jar$/ { printf "%s:", $0 }')
if [[ -z $jars ]]; then
  printf 'The resolved Leiningen classpath contains no dependency jars.\n' >&2
  exit 1
fi
for mode in baseline candidate; do
  if [[ $mode == baseline ]]; then pin=$baseline; else pin=$candidate; fi
  repo="$proof_dir/$mode"
  classpath="$repo/src:$repo/src/shared:$repo/resources:$proof_dir/afterglow/src:$proof_dir/afterglow/resources:$jars"
  (cd "$repo" && XDG_CACHE_HOME="$proof_dir/cache" java -Djava.io.tmpdir="$proof_dir/tmp" -Duser.home="$proof_dir/home" \
    -Djava.awt.headless=true -XX:+UseSerialGC -XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 -Xmx640m \
    -cp "$classpath" clojure.main "$here/capture.clj" "$mode" "$pin" "$afterglow" "$output/$mode.edn" "$output/$mode.csv")
done
python3 "$here/draw.py" "$output" "$baseline" "$candidate" "$afterglow"
