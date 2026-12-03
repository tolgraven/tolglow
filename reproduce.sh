#!/usr/bin/env bash
set -euo pipefail
# Usage: bash reproduce.sh /path/to/tolglow /path/to/afterglow
proof=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
tolglow=${1:?Tolglow checkout required}
afterglow=${2:?Afterglow checkout required}
base=53380b550a044f70187c98bc6c1502f643601fad
merged=d289976648c90515ef3bf44486e11a18a0f62f31
companion=7cb560a92686aab8e034f15b3aa77c69efe76ddf
scratch=$(mktemp -d)
trap 'rm -rf -- "$scratch"' EXIT
export AFTERGLOW_ROOT="$scratch/afterglow"
mkdir -p "$AFTERGLOW_ROOT" "$scratch/tolglow"
git -C "$afterglow" archive "$companion" src resources project.clj | tar -xf - -C "$AFTERGLOW_ROOT"
lein_opts=()
if [ "${EVIDENCE_LEIN_OFFLINE:-0}" = 1 ]; then
  lein_opts=(-o)
fi
for phase in before after; do
  revision=$base
  if [ "$phase" = after ]; then revision=$merged; fi
  project="$scratch/tolglow/$phase"
  mkdir -p "$project"
  git -C "$tolglow" archive "$revision" src dev test resources project.clj | tar -xf - -C "$project"
  (cd "$project" && lein "${lein_opts[@]}" with-profile +test run -m clojure.main "$proof/capture_probe.clj" "$phase" "$revision" "$proof")
done
cmp "$proof/before-injected.csv" "$proof/after-injected.csv"
mv "$proof/before-injected.csv" "$proof/injected.csv"
rm "$proof/after-injected.csv"
if [ "${EVIDENCE_CAPTURE_ONLY:-0}" != 1 ]; then
  MPLCONFIGDIR="$scratch/matplotlib" python3 "$proof/render.py"
fi
