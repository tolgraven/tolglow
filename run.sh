#!/usr/bin/env bash
set -euo pipefail
: "${TOLGLOW_ROOT:?Path to a Tolglow git checkout with all three revisions}"
: "${LEIN_CLASSPATH:?Use the paired candidate Leiningen classpath}"
out=$(cd "$(dirname "$0")" && pwd)
tmp=$(mktemp -d)
trap 'rm -rf -- "$tmp"' EXIT
base=5558fc51beb82393f485ecb405d52826e2298025
candidate=f5ca78a2c6180f47552ac0564874a3a09f3604e7
archive=6901c0808131b95a98b830dc3c56980b455f3d16
mkdir -p "$tmp/baseline/audio" "$tmp/tolglow/qa"
git -C "$TOLGLOW_ROOT" archive "$candidate" src | tar -xf - -C "$tmp"
for file in shape shape_worker capture; do
  git -C "$TOLGLOW_ROOT" show "$base:src/tolglow/audio/$file.clj" |
    sed -E 's/tolglow\.audio\.(shape-worker|capture|shape)([] )]|$)/baseline.audio.\1\2/g' > "$tmp/baseline/audio/$file.clj"
done
git -C "$TOLGLOW_ROOT" show "$archive:dev/tolglow/qa/audio_lfo.clj" > "$tmp/tolglow/qa/audio_lfo.clj"
java -Xmx768m -XX:ActiveProcessorCount=2 -Djava.awt.headless=true \
  -cp "$tmp:$tmp/src:$tmp/src/shared:$LEIN_CLASSPATH" clojure.main "$out/${1:-replay}.clj"
