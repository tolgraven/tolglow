#!/usr/bin/env bash
set -euo pipefail
study=$(cd -- "$(dirname -- "$0")" && pwd)
export ROOM_SOURCE=${ROOM_SOURCE:-/workspace/tolglow}
export ROOM_REF=${ROOM_REF:-3cac2abef51b18dde1643a6b4105e9ff2c755b15}
room_dependencies=${ROOM_DEPS:-/workspace/worktrees/tolglow-studio-182-current-master/node_modules}
output=${1:-$study/results}
exec 9>"${ROOM_TEST_LOCK:-/tmp/tolglow-dec03-owner-tests.lock}"
flock 9
checkout=$(mktemp -d /dev/shm/tolglow-610.XXXXXX)
trap 'rm -rf -- "$checkout"' EXIT
cd "$checkout"
git -C "$ROOM_SOURCE" archive "$ROOM_REF" js/preview | tar -x
mkdir node_modules
ln -s "$room_dependencies/three" "$room_dependencies/esbuild" "$room_dependencies/playwright-core" node_modules/
mkdir node_modules/postprocessing
cp "$study/"{run-probe.mjs,bloom-probe.mjs,postprocessing-6.39.6.tgz} .
tar -xzf postprocessing-6.39.6.tgz --strip-components=1 -C node_modules/postprocessing
node run-probe.mjs "$output"
