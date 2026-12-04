#!/usr/bin/env bash
set -euo pipefail
if (( $# != 1 )); then
  echo 'Usage: bash run.sh CANDIDATE_COMMIT' >&2
  exit 2
fi
probe_dir=$(cd -- "$(dirname -- "$0")" && pwd)
tolglow_repo=${TOLGLOW_REPO:-$(git rev-parse --show-toplevel)}
afterglow_repo=${AFTERGLOW_REPO:-$(dirname -- "$tolglow_repo")/afterglow}
classpath_file=${CACHED_CLASSPATH_FILE:?Set CACHED_CLASSPATH_FILE to a JVM classpath file from the paired project}
output_dir=${OUTPUT_DIR:-"$probe_dir/reproduced"}
mkdir -p -- "$output_dir"
output_dir=$(cd -- "$output_dir" && pwd)
baseline=$(git -C "$tolglow_repo" rev-parse '4a5417e62a6^{commit}')
candidate=$(git -C "$tolglow_repo" rev-parse "$1^{commit}")
afterglow=$(git -C "$afterglow_repo" rev-parse 'dde534b4618eab0747e04ef53177df9b087c9127^{commit}')
[[ "$baseline" != "$candidate" ]]
scratch=$(mktemp -d)
trap 'rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch"/{candidate,baseline,paired,jvm-tmp}
cp -- "$probe_dir/probe.clj" "$scratch/probe.clj"
for arm in baseline candidate; do
  GIT_NO_LAZY_FETCH=1 git -C "$tolglow_repo" archive "${!arm}" src resources | tar -xf - -C "$scratch/$arm"
done
GIT_NO_LAZY_FETCH=1 git -C "$afterglow_repo" archive "$afterglow" src resources | tar -xf - -C "$scratch/paired"
jars=$(python3 - "$classpath_file" <<'PY'
from pathlib import Path
import sys

jars = [path for path in Path(sys.argv[1]).read_text().strip().split(":") if path.endswith(".jar")]
assert jars and all(Path(path).is_file() for path in jars), "A cached dependency jar is missing"
print(":".join(jars))
PY
)
java_options=(-Djava.awt.headless=true "-Djava.io.tmpdir=$scratch/jvm-tmp"
              -XX:ActiveProcessorCount=2 -Xms256m -Xmx768m -XX:+UseSerialGC)
{
  printf 'Baseline %s\nCandidate %s\nAfterglow %s\n' "$baseline" "$candidate" "$afterglow"
  printf 'JVM flags %s\n' "${java_options[*]/$scratch/<scratch>}"
  java -version
  uname -sm
  lscpu | sed -n '/^Model name:/p'
  if [[ -r /sys/fs/cgroup/cpu.max ]]; then
    printf 'CPU quota per period '
    cat /sys/fs/cgroup/cpu.max
  fi
} > "$output_dir/sources.txt" 2>&1
run() {
  local arm=$1 fork=$2
  local app="$scratch/$arm"
  local paired="$scratch/paired"
  local cp="$app/src:$app/src/shared:$app/resources:$paired/src:$paired/resources:$jars"
  local mode=${RUN_MODE:-both}
  local logfile="$output_dir/$arm-$fork"
  if [[ "$mode" == public ]]; then
    logfile="$output_dir/$arm-public"
  fi
  (
    cd -- "$app"
    env -u JAVA_TOOL_OPTIONS -u JDK_JAVA_OPTIONS java "${java_options[@]}" -cp "$cp" clojure.main "$scratch/probe.clj" "$arm" "$fork" "$mode"
  ) > "$logfile.edn" 2> "$logfile.err"
}
if [[ ${RUN_MODE:-both} == public ]]; then
  run baseline 1 &
  baseline_pid=$!
  run candidate 1 &
  candidate_pid=$!
  failed=0
  wait "$baseline_pid" || failed=1
  wait "$candidate_pid" || failed=1
  exit "$failed"
fi
failed=0
run_cases=('baseline 1' 'candidate 1' 'candidate 2' 'baseline 2')
if [[ ${RUN_FORKS:-both} == 1 ]]; then
  run_cases=('baseline 1' 'candidate 1')
fi
for run_order in "${run_cases[@]}"; do
  read -r arm fork <<< "$run_order"
  printf 'Running %s fork %s\n' "$arm" "$fork"
  if ! run "$arm" "$fork"; then
    tail -18 "$output_dir/$arm-$fork.err" >&2
    failed=1
  fi
done
exit "$failed"
