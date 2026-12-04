#!/usr/bin/env bash
set -eu
probe=$(cd "$(dirname "$0")"; pwd)
tl=$1
ag=$2
stock=$3
candidate=$4
pair=$5
jars=$6
scratch=$(mktemp -d /dev/shm/grid-wire.XXXXXX)
trap 'rm -rf "$scratch"' EXIT
mkdir "$scratch/show" "$scratch/afterglow" "$scratch/overlay"
git -C "$tl" archive "$stock" src dev resources | tar -x -C "$scratch/show"
git -C "$ag" archive "$pair" src resources | tar -x -C "$scratch/afterglow"
mkdir -p "$scratch/overlay/tolglow"
git -C "$tl" show "$candidate:src/tolglow/cue_timing.clj" > "$scratch/overlay/tolglow/cue_timing.clj"
classpath=$(tr ':' '\n' < "$jars" | grep '\.jar$' | paste -sd: -)
cd "$scratch/show"
srcpath="src:src/shared:dev:resources:$scratch/afterglow/src:$scratch/afterglow/resources:$classpath"
for arm in stock candidate; do
  mkdir -p "$scratch/$arm" "$probe/$arm"
  if [[ "$arm" == candidate ]]; then srcpath="$scratch/overlay:$srcpath"; fi
  java -Xmx1g -XX:ActiveProcessorCount=2 -XX:TieredStopAtLevel=1 -cp "$srcpath" clojure.main "$probe/capture.clj" "$scratch/$arm" > "$probe/$arm/run.log" 2>&1
  cp "$scratch/$arm/capture.json" "$probe/$arm/"
done
cmp "$scratch/stock/frames.artdmx" "$scratch/candidate/frames.artdmx"
cmp "$probe/stock/capture.json" "$probe/candidate/capture.json"
cat "$probe/candidate/capture.json"
