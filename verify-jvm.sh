#!/usr/bin/env bash
set -euo pipefail
repo=/workspace/worktrees/tolglow-850-committed-look
afterglow=b191f62a1a4f48bf97af9c85d461fa2254aa32e6
exec 9>/tmp/tolglow-dec03-owner-tests.lock
flock -w 1800 9
scratch=$(mktemp -d /dev/shm/tol850-look.XXXXXX)
trap 'rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch"/{afterglow,tmp,cache,config,state,lein,user}
export AFTERGLOW_ROOT="$scratch/afterglow" TMPDIR="$scratch/tmp" XDG_CACHE_HOME="$scratch/cache" XDG_CONFIG_HOME="$scratch/config" XDG_STATE_HOME="$scratch/state" LEIN_HOME="$scratch/lein"
export PATH="/workspace/.tools/tolglow-lein:$PATH"
export JAVA_TOOL_OPTIONS="-Xmx900m -XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 -Djava.io.tmpdir=$TMPDIR -Duser.home=$scratch/user"
cp /tmp/tolglow-studio-182-evidence/browser-lein/profiles.clj "$LEIN_HOME/"
git --git-dir=/tmp/dec02-glow/graphs/afterglow archive "$afterglow" src resources project.clj | tar -xf - -C "$AFTERGLOW_ROOT"
cd "$repo"
lein -o "$@"
