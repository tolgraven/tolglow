#!/usr/bin/env bash
set -euo pipefail

usage='Usage: bash replay.sh TOLGLOW_CHECKOUT AFTERGLOW_CHECKOUT [OUTPUT_DIRECTORY]'
evidence_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
app_dir=$(cd -- "${1:?$usage}" && pwd)
AFTERGLOW_ROOT=$(cd -- "${2:?$usage}" && pwd)
export AFTERGLOW_ROOT
output=${3:-timeline-touch-replay}
mkdir -p -- "$output"
output=$(cd -- "$output" && pwd)
export TIMELINE_EXPECT_RECONNECT_STATUS=${TIMELINE_EXPECT_RECONNECT_STATUS:-1}

cd -- "$app_dir"
lein run -m clojure.main "$evidence_dir/preview.clj" "$evidence_dir/touch.mjs" "$output"
