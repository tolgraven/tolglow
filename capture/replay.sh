#!/usr/bin/env bash
set -euo pipefail
revisions_root=$1
output=$2
kind=$3
revision=$4
assets=${5:-}
if [[ -n "$assets" ]]; then assets=$(realpath "$assets"); fi
bundle=$(cd "$(dirname "$0")" && pwd)
: "${AFTERGLOW_ROOT:?Set AFTERGLOW_ROOT to the paired Afterglow checkout}"
work=$(mktemp -d "${TOL967_SCRATCH:-${TMPDIR:-/tmp}}/tol967-replay.XXXXXX")
repo="$work/repo"
control="$work/control"
mkdir -p "$repo" "$control" "$output" "$work/tmp"
export TMPDIR="$work/tmp"
output=$(cd "$output" && pwd)
cleanup() {
  if [[ -n ${host:-} ]]; then
    touch "$control/shutdown"
    wait "$host" || true
  fi
  rm -rf "$work"
}
trap cleanup EXIT
git -C "$revisions_root" archive "$revision" project.clj package.json package-lock.json shadow-cljs.edn dev js resources src test | tar -xf - -C "$repo"
cd "$repo"
npm --cache "$work/npm" ci --no-audit --no-fund > "$output/$kind-npm-ci.log" 2>&1
if [[ -n "$assets" ]]; then
  tar -xzf "$assets"
else
  npm --cache "$work/npm" run studio:build > "$output/$kind-release.log" 2>&1
fi
export PLAYWRIGHT_MODULE="$repo/node_modules/playwright-core"
bash "$bundle/run-host.sh" "$repo" "$control" > "$output/$kind-host.log" 2>&1 &
host=$!
node "$bundle/browser-check.cjs" "$control" "$output" "$kind" "$revision" > "$output/$kind-browser.log" 2>&1
