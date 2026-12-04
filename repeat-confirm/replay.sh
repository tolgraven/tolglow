#!/usr/bin/env bash
set -euo pipefail

if [[ $# -lt 4 || $# -gt 5 || ! ${4-} =~ ^(original|fixed)$ ]]; then
  printf 'Usage: bash replay.sh TOLGLOW_CHECKOUT AFTERGLOW_CHECKOUT TOLGLOW_REVISION original|fixed [AFTERGLOW_REVISION]\n' >&2
  exit 2
fi

script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
tolglow_checkout=$1
afterglow_checkout=$2
tolglow_revision=$(git -C "$tolglow_checkout" rev-parse --verify --end-of-options "$3^{commit}")
afterglow_revision=$(git -C "$afterglow_checkout" rev-parse --verify --end-of-options "${5:-66dde0b4e195f4138329d03d5c455d1dffe2c59f}^{commit}")
mode=$4
stage=$(mktemp -d "${TMPDIR:-/tmp}/push-checkpoint-registration.XXXXXX")
trap 'rm -rf -- "$stage"' EXIT

printf 'Tolglow %s\nAfterglow %s\nMode %s\n' "$tolglow_revision" "$afterglow_revision" "$mode"
mkdir -p "$stage"/{tolglow,afterglow,tmp}
git -C "$tolglow_checkout" archive "$tolglow_revision" src test dev resources project.clj | tar xf - -C "$stage/tolglow"
git -C "$afterglow_checkout" archive "$afterglow_revision" src test resources project.clj | tar xf - -C "$stage/afterglow"
export AFTERGLOW_ROOT="$stage/afterglow"
cd "$stage/tolglow"
python3 "$script_dir/instrument.py" test/tolglow/controllers/content_browser_display_test.clj "$mode"
test_classpath=$("${LEIN:-lein}" classpath)
java -Djava.awt.headless=true -Djava.io.tmpdir="$stage/tmp" -cp "$test_classpath" clojure.main "$script_dir/run-selected.clj"
