#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 6 ]]; then
  printf 'Usage: %s TOLGLOW_REPO TOLGLOW_REV AFTERGLOW_REPO AFTERGLOW_REV LEIN_CLASSPATH_FILE OUTPUT\n' "$0" >&2
  exit 2
fi

package_dir=$(cd -- "$(dirname -- "$0")" && pwd)
tolglow_repo=$(realpath -- "$1")
tolglow_rev=$(git -C "$tolglow_repo" rev-parse --verify "${2}^{commit}")
afterglow_repo=$(realpath -- "$3")
afterglow_rev=$(git -C "$afterglow_repo" rev-parse --verify "${4}^{commit}")
classpath_file=$(realpath -- "$5")
mkdir -p -- "$6"
output=$(realpath -- "$6")
trace_root=$(mktemp -d)
trap 'rm -rf -- "$trace_root"' EXIT

mkdir -p "$trace_root"/{tolglow,afterglow,home,cache,jtmp}
git -C "$tolglow_repo" archive "$tolglow_rev" src resources | tar -xf - -C "$trace_root/tolglow"
git -C "$afterglow_repo" archive "$afterglow_rev" src resources | tar -xf - -C "$trace_root/afterglow"

# Resolve source roots exclusively from the archived revisions. Keep only installed dependency jars.
jars=$(tr ':' '\n' < "$classpath_file" | awk '/\.jar$/ { if (count++) printf ":"; printf "%s", $0 }')
if [[ -z "$jars" ]]; then
  printf 'No dependency jars in %s\n' "$classpath_file" >&2
  exit 2
fi
classpath="src:src/shared:resources:$trace_root/afterglow/src:$trace_root/afterglow/resources:$jars"
export XDG_CACHE_HOME="$trace_root/cache"

cd "$trace_root/tolglow"
{
  printf 'Tolglow %s\nAfterglow %s\n' "$tolglow_rev" "$afterglow_rev"
  java -version 2>&1
} > "$output/sources.txt"

capture() {
  java -XX:+UseSerialGC -XX:ActiveProcessorCount=2 -XX:TieredStopAtLevel=1 -Xmx768m \
    -Djava.awt.headless=true "-Duser.home=$trace_root/home" "-Djava.io.tmpdir=$trace_root/jtmp" \
    -cp "$classpath" clojure.main "$package_dir/probes/$1" > "$output/$2"
}

capture probe.clj results.edn
capture tempo-probe.clj tempo-results.edn
