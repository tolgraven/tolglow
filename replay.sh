#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 3 ]]; then
  echo "Usage: $0 TOLGLOW_ROOT AFTERGLOW_ROOT DEPENDENCY_CLASSPATH_FILE" >&2
  exit 2
fi

proof_dir=$(cd -- "$(dirname -- "$0")" && pwd)
tolglow_root=$(cd -- "$1" && pwd)
afterglow_root=$(cd -- "$2" && pwd)
# Existing host classpath files may include application source directories.
# Retain only the resolved dependency jars and put the two supplied trees first.
IFS=: read -r -a classpath_entries <<< "$(cat -- "$3")"
classpath="$tolglow_root/src:$tolglow_root/src/shared:$tolglow_root/resources:$afterglow_root/src:$afterglow_root/resources"
for entry in "${classpath_entries[@]}"; do
  if [[ "$entry" == *.jar && -f "$entry" ]]; then
    classpath+=":$entry"
  fi
done

export TOL_REPLAY_REVISION=${TOL_REPLAY_REVISION:-$(git -C "$tolglow_root" rev-parse HEAD)}
export AFTERGLOW_REPLAY_REVISION=${AFTERGLOW_REPLAY_REVISION:-$(git -C "$afterglow_root" rev-parse HEAD)}
cd -- "$proof_dir"
java -Djava.awt.headless=true -Djava.io.tmpdir="$proof_dir" -Xmx1500m -cp "$classpath" clojure.main "$proof_dir/capture.clj" "$proof_dir/result.json"
python "$proof_dir/render.py" "$proof_dir/result.json"
