#!/usr/bin/env bash
set -euo pipefail

root=$(cd "$(dirname "$0")" && pwd)
app=${TOLGLOW_ROOT:-/workspace/tolglow}
fork=${AFTERGLOW_ROOT:-/workspace/afterglow}
jars=${LEIN_JARS:-$(tr ':' '\n' </workspace/artifacts/tolglow-921-cpu-fields/benchmark.classpath | rg '/(clojure/1.12.7|spec.alpha/0.5.238|core.specs.alpha/0.4.74)/' | paste -sd:)}
master=25f752842c50ed2ac5c1794e92bf3992fdaefb03
guard=2950ad24ec00780a8f7cff36057b080910c923a8
yin=8c2698200af525b07de84ae9cda92b42d3c83fb3
afterglow=b191f62a1a4f48bf97af9c85d461fa2254aa32e6
scratch=$(mktemp -d /tmp/tol912-refine-sources.XXXXXX)
trap 'rm -rf "$scratch"' EXIT
cd "$scratch"
mkdir -p {master,guard}/{src/tolglow/audio,src/candidate,test/tolglow/audio} afterglow
for path in src/tolglow/audio/{shape_worker,fixtures}.clj test/tolglow/audio/shape_test.clj; do
  git -C "$app" show "$master:$path" > "master/$path"
  cp "master/$path" "guard/$path"
done
git -C "$app" show "$master:src/tolglow/audio/shape.clj" > master/src/tolglow/audio/shape.clj
git -C "$app" show "$guard:src/tolglow/audio/shape.clj" > guard/src/tolglow/audio/shape.clj
git -C "$app" show "$guard:test/tolglow/audio/shape_test.clj" > guard/test/tolglow/audio/shape_test.clj
(cd guard && git apply "${GENERATION_PATCH:-$root/generation-on-guard.patch}")
git -C "$app" diff "$yin^" "$yin" -- src/tolglow/audio/shape.clj test/tolglow/audio/shape_test.clj | (cd guard && git apply)
git -C "$fork" show "$afterglow:src/afterglow/time.clj" > afterglow/time.clj
cmp "$scratch/afterglow/time.clj" <(git -C "$fork" show baf6c368:src/afterglow/time.clj)
for arm in master guard; do
  python3 "$root/candidate.py" "$arm/src/tolglow/audio/shape.clj" |
    sed 's/^(ns tolglow.audio.shape$/(ns candidate.shape/' > "$arm/src/candidate/shape.clj"
done
python3 "$root/candidate.py" master/src/tolglow/audio/shape.clj > master-candidate-shape.clj
diff -u --label a/src/tolglow/audio/shape.clj --label b/src/tolglow/audio/shape.clj master/src/tolglow/audio/shape.clj master-candidate-shape.clj > "$root/difference-kernel.patch" || test "$?" -eq 1
for run in "$@"; do
  arm=${run%:*}
  mode=${run#*:}
  java -Xms768m -Xmx768m -XX:ActiveProcessorCount=2 -Djava.awt.headless=true -cp "$scratch/$arm/src:$scratch/$arm/test:$scratch:$jars" clojure.main "$root/probe.clj" "$arm" "$mode"
done
