#!/usr/bin/env bash
set -euo pipefail
if [[ "$#" -lt 3 ]]; then
  printf 'Usage: %s TOLGLOW_REPO AFTERGLOW_REPO JVM_CLASSPATH_FILE [PACKETS_EDN]\n' "$0" >&2
  exit 2
fi
evidence=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
tol_repo=$(git -C "$1" rev-parse --show-toplevel)
after_repo=$(git -C "$2" rev-parse --show-toplevel)
jars_file=$(realpath "$3")
packets=${4:-"$PWD/packets.edn"}
tol=2027358f71b484439cc622079afe369b8d194cc9
after=dde534b4618eab0747e04ef53177df9b087c9127
scratch_root=${TOLGLOW_827_SCRATCH_ROOT:-"${TMPDIR:-/tmp}"}
scratch=$(mktemp -d "$scratch_root/tolglow-827-owner.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
export AFTERGLOW_ROOT="$scratch/afterglow" XDG_CACHE_HOME="$scratch/cache" TMPDIR="$scratch/tmp"
mkdir -p "$scratch"/{tolglow,afterglow,home,cache,tmp}
git -C "$tol_repo" archive "$tol" src resources test dev project.clj | tar -xf - -C "$scratch/tolglow"
git -C "$after_repo" archive "$after" src resources project.clj | tar -xf - -C "$AFTERGLOW_ROOT"
cd "$scratch/tolglow"
jars=$(tr ':' '\n' < "$jars_file" | awk '/[.]jar$/ { printf "%s:", $0 }')
if [[ -z "$jars" ]]; then
  printf 'Classpath file contains no dependency jars.\n' >&2
  exit 2
fi
printf 'Tolglow %s\nAfterglow %s\n' "$tol" "$after"
jvm=("${TOLGLOW_827_JAVA:-java}" -XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 -XX:+UseSerialGC
     -Xmx900m "-Djava.io.tmpdir=$TMPDIR" "-Duser.home=$scratch/home" -Djava.awt.headless=true
     -cp "src:src/shared:test:dev:resources:$AFTERGLOW_ROOT/src:$AFTERGLOW_ROOT/resources:$jars" clojure.main)
if [[ -n "${TOLGLOW_827_LOCAL_LOCK:-}" ]]; then
  flock -w 25 -E 78 "$TOLGLOW_827_LOCAL_LOCK" "${jvm[@]}" "$evidence/probe.clj" "$packets"
else
  "${jvm[@]}" "$evidence/probe.clj" "$packets"
fi
