#!/usr/bin/env bash
set -euo pipefail
if (( $# != 3 )); then
  printf 'Usage: bash %s TOLGLOW_REPO AFTERGLOW_REPO OUTPUT_DIRECTORY\n' "$0" >&2
  exit 2
fi
artifact=$(cd -- "$(dirname -- "$0")" && pwd)
tolglow_repo=$(cd -- "$1" && pwd)
afterglow_repo=$(cd -- "$2" && pwd)
mkdir -p -- "$3"
output=$(cd -- "$3" && pwd)
tolglow=$(git -C "$tolglow_repo" rev-parse 'b43a2b036c4a2a628c7d0daa48c5878aef893b7c^{commit}')
afterglow=$(git -C "$afterglow_repo" rev-parse 'dde534b4618eab0747e04ef53177df9b087c9127^{commit}')
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tolglow-831-studio.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
export AFTERGLOW_ROOT="$scratch/afterglow" XDG_CACHE_HOME="$scratch/cache" XDG_STATE_HOME="$scratch/state"
mkdir -p "$scratch"/{source,afterglow,tmp,captures}
git -C "$tolglow_repo" archive "$tolglow" project.clj package.json package-lock.json shadow-cljs.edn dev js resources src test | tar -xf - -C "$scratch/source"
git -C "$afterglow_repo" archive "$afterglow" project.clj src resources | tar -xf - -C "$AFTERGLOW_ROOT"
cd "$scratch/source"
npm ci --no-audit --no-fund
npm run studio:build 2>&1 | tee "$output/studio-build.log"
if [[ -z ${CHROMIUM_PATH:-} ]]; then
  npx playwright-core install chromium
fi
lein classpath "$scratch/classpath.txt"
export TOLGLOW_JVM_CLASSPATH="$(cat "$scratch/classpath.txt")"
cp -- "$artifact/verify-browser.mjs" ./verify-retarget-browser.mjs
node verify-retarget-browser.mjs "$scratch/captures" "$artifact/capture-owner.clj" "$scratch/tmp"
bash "$artifact/render-gif.sh" "$scratch/captures/frames" "$scratch/captures/agent-retarget-studio.gif"
for path in agent-retarget-desktop.png agent-retarget-phone.png agent-retarget-studio.gif browser-report.json; do
  cp -- "$scratch/captures/$path" "$output/$path"
done
