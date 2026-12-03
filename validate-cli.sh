#!/usr/bin/env bash
set -euo pipefail

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)
launcher="$here/run.sh"
scratch=$(mktemp -d "${TMPDIR:-/tmp}/tolglow-1016-cli.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
export TOLGLOW_1016_JFR_FILE=

expect_status() {
  local expected=$1 status=0
  shift
  "$@" > "$scratch/output" 2>&1 || status=$?
  if [[ $status != "$expected" ]]; then
    printf 'Expected status %s, got %s\n' "$expected" "$status" >&2
    cat "$scratch/output" >&2
    return 1
  fi
}

expect_status 0 "$launcher" --help
expect_status 64 "$launcher"
expect_status 64 "$launcher" deadline master
expect_status 64 "$launcher" deadline wrong natural
expect_status 64 "$launcher" deadline master control
expect_status 64 "$launcher" batch injected
expect_status 64 env TOLGLOW_1016_JFR_FILE=relative.jfr "$launcher" batch control
printf 'keep this file\n' > "$scratch/recording.jfr"
expect_status 64 env TOLGLOW_1016_JFR_FILE="$scratch/recording.jfr" "$launcher" batch control
[[ $(cat "$scratch/recording.jfr") == 'keep this file' ]]
printf 'Validated help, seven invalid invocations, and existing-file protection.\n'
