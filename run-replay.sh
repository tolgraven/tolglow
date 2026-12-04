#!/usr/bin/env bash
set -euo pipefail

if (( $# != 3 )); then
  printf 'Usage: %s TOLGLOW_CHECKOUT AFTERGLOW_CHECKOUT OUTPUT_DIRECTORY\n' "$0" >&2
  exit 2
fi

evidence=$(cd "$(dirname "$0")" && pwd)
tolglow=$(cd "$1" && pwd)
afterglow=$(cd "$2" && pwd)
mkdir -p "$3"
export SIGNED_ZERO_CAPTURE=$(cd "$3" && pwd)
base=fc2ad9d36b7bbbf0f71f3fc0d315710581dadb92
push=e5ff83a7343823e1cd4752f606592388fc028dfe
pin=49fbf573edd417e22d3776e2e6e39ddfd49d0e53
paired=bf798e99af8ff9f86a67e24d4e17ab58e0107dad
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tolglow-signed-zero.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
mkdir "$scratch/tolglow" "$scratch/afterglow"

git -C "$tolglow" archive "$push" | tar -x -C "$scratch/tolglow"
git -C "$afterglow" archive "$paired" project.clj src resources | tar -x -C "$scratch/afterglow"
cd "$scratch/tolglow"
git -C "$tolglow" diff --binary "$base" "$pin" | git apply
export AFTERGLOW_ROOT="$scratch/afterglow"
export TMPDIR="$scratch"
export XDG_CACHE_HOME="$scratch/cache"
printf '#1200 %s\n#1202 %s\nAfterglow %s\n' "$push" "$pin" "$paired"
java -Djava.awt.headless=true -cp "$(lein classpath):test" clojure.main "$evidence/probe.clj" "$SIGNED_ZERO_CAPTURE"
cp "$evidence/signed_zero_probe_test.cljs" src/studio/tolglow/studio/
npm ci --cache "$scratch/npm" --no-audit --no-fund
npm run studio:test
