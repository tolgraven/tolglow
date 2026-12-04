#!/usr/bin/env bash
set -euo pipefail

usage() {
  cat <<'HELP'
Usage: tol1053-184-palette-replay.sh <tolglow SHA> <afterglow SHA> <output dir> [plan|focused|screen|all]

plan (default) reads the Git objects and prints the pin and build plan.
focused runs Afterglow Push 3/MPE tests, Tolglow palette/hold tests and the independent replay.
screen runs the published release Chromium capture and checks its deterministic receipt.
all runs focused, then screen. Sources are read with git archive into scratch directories.

Source stores can be overridden with TOLGLOW_REPOSITORY and AFTERGLOW_REPOSITORY.
PUSH_REPLAY_TMPDIR defaults to /dev/shm on Linux, otherwise the system temporary directory.
PUSH_REPLAY_LEIN_PROFILE can point to a Lein profiles.clj for the local offline cache.
PUSH_REPLAY_NPM_CACHE can point to an npm cache for offline npm ci.
PUSH_REPLAY_CHROMIUM overrides the published harness's /usr/bin/chromium.
PUSH_REPLAY_INDEPENDENT overrides the path of the existing independent test file.
To reuse a release, supply the full PUSH_REPLAY_STUDIO_ASSETS directory and its verified
PUSH_REPLAY_ASSET_TOLGLOW_SHA and PUSH_REPLAY_ASSET_AFTERGLOW_SHA. The runner checks
source equivalence. A mismatch stops the run so a fresh build can be selected.
HELP
}

if [[ ${1:-} == --help ]]; then usage; exit; fi
if [[ $# -lt 3 || $# -gt 4 ]]; then usage >&2; exit 2; fi
mode=${4:-plan}
case "$mode" in plan|focused|screen|all) ;; *) usage >&2; exit 2 ;; esac

tolglow=${TOLGLOW_REPOSITORY:-/workspace/tolglow}
afterglow=${AFTERGLOW_REPOSITORY:-/workspace/afterglow}
published=d0c8a1259e7a88c32239cb3ee00a7f08607ecce2
independent=${PUSH_REPLAY_INDEPENDENT:-/workspace/artifacts/tolglow-1053-independent-review/independent_1053_test.clj}
archive_frontend=a5e4f0556c56005cf3ab1a0c71c010eaaf6c6eb9
studio_assets=${PUSH_REPLAY_STUDIO_ASSETS:-}
chromium=${PUSH_REPLAY_CHROMIUM:-/usr/bin/chromium}
frontend=(project.clj package.json package-lock.json shadow-cljs.edn dev/tolglow/build_manifest.clj
          dev/studio-node-globals.cjs src/studio src/shared js resources/studio)
# The excluded device implementations are JVM-only. Check all other paired source
# and resource inputs, including shared CLJC code and any browser macro sources.
companion_frontend=(project.clj src resources ':(exclude)src/afterglow/control/devices/push_3.clj'
                    ':(exclude)src/afterglow/control/devices/mpe.clj')

if [[ ! $1 =~ ^[0-9a-fA-F]{40}$ || ! $2 =~ ^[0-9a-fA-F]{40}$ ]]; then
  printf 'Pass both exact full commit SHAs.\n' >&2
  exit 2
fi
tg=$(git -C "$tolglow" rev-parse --verify "$1^{commit}")
ag=$(git -C "$afterglow" rev-parse --verify "$2^{commit}")
git -C "$tolglow" cat-file -e "$published:capture.clj"
git -C "$tolglow" cat-file -e "$published:receipt.edn"

verify_assets() {
  local frontend_sha=${PUSH_REPLAY_ASSET_TOLGLOW_SHA:?Set the Tolglow SHA for the built Studio assets}
  local companion_sha=${PUSH_REPLAY_ASSET_AFTERGLOW_SHA:?Set the Afterglow SHA for the built Studio assets}
  local frontend_revision companion_revision
  frontend_revision=$(git -C "$tolglow" rev-parse --verify "$frontend_sha^{commit}")
  companion_revision=$(git -C "$afterglow" rev-parse --verify "$companion_sha^{commit}")
  if ! git -C "$tolglow" diff --quiet "$frontend_revision" "$tg" -- "${frontend[@]}" ||
     ! git -C "$afterglow" diff --quiet "$companion_revision" "$ag" -- "${companion_frontend[@]}"; then
    printf 'The supplied release differs in build inputs. Unset PUSH_REPLAY_STUDIO_ASSETS to build this pair.\n' >&2
    return 1
  fi
  test -s "$studio_assets/js/main.js"
  test -s "$studio_assets/compute/runtime/transport.js"
  test -s "$studio_assets/push-display.css"
  printf 'Reusing the source-equivalent Studio release from %s and %s\n' "$frontend_revision" "$companion_revision"
}

print_plan() {
  printf 'Tolglow %s\nAfterglow %s\nPublished browser capture %s:capture.clj\n' "$tg" "$ag" "$published"
  printf 'Tolglow workflow references to requested companion:\n'
  git -C "$tolglow" grep -n -F "$ag" "$tg" -- .github/workflows/tests.yml .github/workflows/performance.yml || true
  if [[ -n $studio_assets ]]; then
    verify_assets
  elif [[ $mode == focused ]]; then
    printf 'Focused tests require no Studio build.\n'
  else
    printf 'Screen will build Studio for the requested pair. Changes from archived frontend:\n'
    git -C "$tolglow" diff --shortstat "$archive_frontend" "$tg" -- "${frontend[@]}"
  fi
}

if [[ $mode == plan ]]; then print_plan; exit; fi
absolute_file() {
  local directory
  directory=$(cd "$(dirname "$1")" && pwd)
  printf '%s/%s\n' "$directory" "$(basename "$1")"
}
if [[ $mode == focused || $mode == all ]]; then
  independent=$(absolute_file "$independent")
fi
if [[ $mode == screen || $mode == all ]]; then
  chromium=$(absolute_file "$chromium")
  if [[ -n $studio_assets ]]; then
    studio_assets=$(cd "$studio_assets" && pwd)
  fi
fi
mkdir -p "$3"
output=$(cd "$3" && pwd)
print_plan | tee "$output/revisions.txt"

if [[ -d /dev/shm ]]; then default_scratch=/dev/shm; else default_scratch=${TMPDIR:-/tmp}; fi
scratch=$(mktemp -d "${PUSH_REPLAY_TMPDIR:-$default_scratch}/tol1053-184-palette.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
mkdir -p "$scratch"/{tolglow,afterglow,tmp,cache}
git -C "$tolglow" archive "$tg" | tar -xf - -C "$scratch/tolglow"
git -C "$afterglow" archive "$ag" project.clj src resources test | tar -xf - -C "$scratch/afterglow"
git -C "$tolglow" show "$published:capture.clj" > "$scratch/capture.clj"
git -C "$tolglow" show "$published:receipt.edn" > "$scratch/published-receipt.edn"

if [[ -d /workspace/.tools/tolglow-lein ]]; then
  export PATH="/workspace/.tools/tolglow-lein:$PATH"
fi
lein_profile=${PUSH_REPLAY_LEIN_PROFILE:-/tmp/tolglow-studio-182-evidence/browser-lein/profiles.clj}
if [[ -f $lein_profile ]]; then
  mkdir -p "$scratch/lein"
  cp "$lein_profile" "$scratch/lein/profiles.clj"
  export LEIN_HOME="$scratch/lein"
fi
export AFTERGLOW_ROOT="$scratch/afterglow" TMPDIR="$scratch/tmp" XDG_CACHE_HOME="$scratch/cache"
export JAVA_TOOL_OPTIONS="${JAVA_TOOL_OPTIONS:--XX:TieredStopAtLevel=1 -XX:ActiveProcessorCount=2 -Xmx950m} -Djava.io.tmpdir=$TMPDIR"

# Coordinate with the workspace's existing release-build and profiled-run lock.
if command -v flock >/dev/null; then
  exec 9>"${PUSH_REPLAY_LOCK:-/tmp/tolglow-dec03-owner-tests.lock}"
  flock 9
fi

cd "$scratch/tolglow"
lein -o classpath > "$output/classpath.log" 2> "$output/lein.log"
cp="test:dev:$AFTERGLOW_ROOT/test:$(tail -n 1 "$output/classpath.log")"

if [[ $mode == focused || $mode == all ]]; then
  test -s "$independent"
  export PUSH_REPLAY_INDEPENDENT="$independent"
  cat > "$scratch/focused.clj" <<'CLJ'
(require '[clojure.test :as test])

(let [namespaces '[afterglow.control.codecs.mpe-test
                   afterglow.control.codecs.push-3-test
                   afterglow.control.devices.mpe-test
                   afterglow.control.devices.push-3-test
                   afterglow.control.devices.push-3-cue-gestures-test
                   tolglow.authoring.variation-control-test
                   tolglow.surface.push-3-cue-grid-test
                   tolglow.surface.push-staging-test
                   tolglow.surface.push-capture-test]]
  (try
    (apply require namespaces)
    (let [{:keys [fail error]} (apply test/run-tests namespaces)]
      (when (pos? (+ fail error))
        (throw (ex-info "Focused controller tests failed" {:fail fail :error error}))))
    (load-file (System/getenv "PUSH_REPLAY_INDEPENDENT"))
    ((requiring-resolve 'tolglow.authoring.independent-1053-test/-main) "candidate")
    (finally (shutdown-agents))))
CLJ
  java -Djava.awt.headless=true -cp "$cp" clojure.main "$scratch/focused.clj" > "$output/focused.log" 2>&1
  tail -8 "$output/focused.log"
fi

if [[ $mode == screen || $mode == all ]]; then
  test -x "$chromium"
  mkdir -p "$output/screen"
  npm_cache=${PUSH_REPLAY_NPM_CACHE:-/tmp/tolglow-610-npm}
  if [[ -d $npm_cache ]]; then
    npm ci --offline --cache "$npm_cache" --no-audit --no-fund > "$output/npm.log" 2>&1
  else
    npm ci --no-audit --no-fund > "$output/npm.log" 2>&1
  fi
  if [[ -n $studio_assets ]]; then
    cp -a "$studio_assets/." resources/studio/
  else
    npm run studio:build > "$output/studio-build.log" 2>&1
  fi
  if command -v sha256sum >/dev/null; then digest=(sha256sum); else digest=(shasum -a 256); fi
  "${digest[@]}" resources/studio/js/main.js resources/studio/compute/runtime/transport.js resources/studio/push-display.css \
    > "$output/studio-assets.sha256"
  "$chromium" --version > "$output/chromium.txt"
  export NODE_PATH="$PWD/node_modules"
  export PUSH_REPLAY_CHROMIUM="$chromium"
  export PUSH_REPLAY_CAPTURE="$scratch/capture.clj"
  export PUSH_REPLAY_PUBLISHED_RECEIPT="$scratch/published-receipt.edn"
  cat > "$scratch/run-screen.clj" <<'CLJ'
(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[tolglow.show :as show])

(let [capture (System/getenv "PUSH_REPLAY_CAPTURE")
      executable (System/getenv "PUSH_REPLAY_CHROMIUM")
      browser-display show/push-browser-display
      output (first *command-line-args*)]
  (try
    ;; Preserve the published scenario and override only the Chromium pathname.
    (if (= executable "/usr/bin/chromium")
      (load-file capture)
      (with-redefs [show/push-browser-display
                    (fn [runtime options]
                      (browser-display runtime (assoc options :browser-executable executable)))]
        (load-file capture)))
    (let [reference (edn/read-string (slurp (System/getenv "PUSH_REPLAY_PUBLISHED_RECEIPT")))
          actual (edn/read-string (slurp (io/file output "receipt.edn")))
          keys [:input :midi :held-stops :first-motion :second-motion :rotated-voice-draft
                :committed :after-undo :fresh-pad-launch]
          undo #(select-keys (:studio-undo %) [:status])
          command-status #(get-in % [:studio-undo :command :status])
          {:keys [headers payloads]} (:usb-transfers actual)]
      (when-not (and (= (select-keys reference keys) (select-keys actual keys))
                     (= (undo reference) (undo actual) {:status 200})
                     (= :accepted (command-status reference) (command-status actual))
                     (pos-int? headers) (= headers payloads))
        (throw (ex-info "The replay disagrees with the published MIDI or saved state"
                        {:reference (select-keys reference keys) :actual (select-keys actual keys)
                         :usb (:usb-transfers actual)})))
      (doseq [stage ["01-cue-grid" "02-palette-open" "03-hold-two-pads" "04-move-first-pad"
                     "05-move-second-pad" "06-reassign-first-pad" "07-cue-grid-return"]]
        (assert (pos? (.length (io/file output (str stage ".png")))) stage))
      (prn {:midi-events (count (:midi actual)) :usb-frame-pairs headers
            :studio-undo (undo actual) :fresh-pad (:fresh-pad-launch actual) :same-stops true}))
    (finally (shutdown-agents))))
CLJ
  java -Djava.awt.headless=true -cp "$cp" clojure.main "$scratch/run-screen.clj" "$output/screen" > "$output/screen.log" 2>&1
  tail -6 "$output/screen.log"
fi
