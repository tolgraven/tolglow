#!/usr/bin/env bash
set -euo pipefail

# Run with JDK 21, real Leiningen and the repository's normal dependency cache.
if [[ $# != 3 || "$3" != baseline && "$3" != corrected ]]; then
    printf 'Usage: %s TOLGLOW_GIT_CHECKOUT AFTERGLOW_GIT_CHECKOUT baseline|corrected\n' "$0" >&2
    exit 2
fi
here=$(cd "$(dirname "$0")" && pwd)
feature=e73decbeb269b10dde4d1e6b89b6c6d749f5f25f
base=53380b550a044f70187c98bc6c1502f643601fad
afterglow=7cb560a92686aab8e034f15b3aa77c69efe76ddf
mode=$3
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tol1056-replay.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT

checkout() {
    local source=$1 path=$2 commit=$3 objects
    shift 3
    objects=$(git -C "$source" rev-parse --path-format=absolute --git-path objects)
    git init --quiet "$path"
    printf '%s\n' "$objects" > "$path/.git/objects/info/alternates"
    git -C "$path" sparse-checkout set "$@"
    git -C "$path" -c advice.detachedHead=false checkout --detach --quiet "$commit"
    git -C "$path" rev-parse HEAD
}

revision=$feature
if [[ "$mode" == baseline ]]; then revision=$base; fi
checkout "$1" "$scratch/tolglow" "$revision" bin dev docs js linux native resources src test test-native
checkout "$2" "$scratch/afterglow" "$afterglow" src dev resources test
if [[ "$mode" == baseline ]]; then
    git -C "$1" show "$feature:test/tolglow/audio_lfo_test.clj" > "$scratch/tolglow/test/tolglow/audio_lfo_test.clj"
fi
cp "$here/audio_lfo_packet_receipt_test.clj" "$scratch/tolglow/test/tolglow/"
export AFTERGLOW_ROOT="$scratch/afterglow"
cd "$scratch/tolglow"
git status --short
lein version
checks=(tolglow.audio-lfo-test/switching-back-to-an-earlier-band-refuses-its-delayed-window
        tolglow.audio-lfo-packet-receipt-test/emit-dimmer-packet-receipt)
if [[ "$mode" == corrected ]]; then
    checks+=(tolglow.audio-lfo-packet-receipt-test/studio-and-repl-share-the-extraction-fence)
fi
lein update-in :jvm-opts into '["-Xmx768m" "-XX:ActiveProcessorCount=2" "-XX:TieredStopAtLevel=1"]' -- test :only "${checks[@]}"
