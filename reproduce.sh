#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 3 ]]; then
  printf 'Usage: %s <Tolglow checkout> <Afterglow checkout> <output directory>\n' "$0" >&2
  exit 2
fi

master=4a5417e62a660fc2f162ed2c92735edf15d91200
patched=832d82823541c18911b3da3e7d31e8d54627ae96
paired=dde534b4618eab0747e04ef53177df9b087c9127
bundle=$(cd -- "$(dirname -- "$0")" && pwd)
tolglow=$(cd -- "$1" && pwd)
afterglow=$(cd -- "$2" && pwd)
mkdir -p -- "$3"
output=$(cd -- "$3" && pwd)
scratch=$(mktemp -d)
trap 'rm -rf -- "$scratch"' EXIT
export AFTERGLOW_ROOT="$scratch/afterglow"
export CHROMIUM_PATH="${CHROMIUM_PATH:-$(command -v chromium || command -v chromium-browser)}"
if [[ ! -x "$CHROMIUM_PATH" ]]; then
  printf 'Set CHROMIUM_PATH to the Chromium executable.\n' >&2
  exit 2
fi
mkdir -p "$AFTERGLOW_ROOT" "$scratch/master" "$scratch/patched"
git -C "$afterglow" archive "$paired" src resources project.clj | tar -xf - -C "$AFTERGLOW_ROOT"

for lane in master patched; do
  git -C "$tolglow" archive "${!lane}" | tar -xf - -C "$scratch/$lane"
  cd "$scratch/$lane"
  npm ci
  npm run studio:build

  git -C "$tolglow" show "$patched:dev/studio/shell-alignment-qa.mjs" > dev/studio/record-navigation-resize.mjs
  python3 "$bundle/record-resize.py" dev/studio/record-navigation-resize.mjs

  if [[ "$lane" == master ]]; then
    captured=false
    for attempt in 1 2 3; do
      attempt_output="$output/master-$attempt"
      if lein run -m tolglow.qa.performance-layout "$attempt_output" dev/studio/record-navigation-resize.mjs; then
        continue
      fi
      if [[ -r "$attempt_output/resize-failed.png" && -r "$attempt_output/resize-trace.json" ]]; then
        captured=true
        printf 'Master clipped Debug in %s\n' "$attempt_output"
        break
      fi
      exit 1
    done
    if ! "$captured"; then
      printf 'Master passed three attempts. The coalesced resize is intermittent.\n'
    fi
  else
    lein run -m tolglow.qa.performance-layout "$output/patched" dev/studio/record-navigation-resize.mjs
    lein run -m tolglow.qa.performance-layout "$output/regular-shell" shell-alignment
  fi
done
