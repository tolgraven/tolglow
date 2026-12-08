# Testing and compatibility gates

Both project manifests now pin Clojure **1.12.8**. Java 25 is the one
supported JVM, the same major version the macOS app bundles; CI uses it with
Leiningen **2.13.1**. `make init` installs the pinned GraalVM Community JDK 25,
Node and Leiningen into `subsystems/`; `bin/test` uses them (and installs a
missing one) through `bin/lib/env.sh`.

A git worktree needs no `make init` of its own: `bin/lib/env.sh` uses the main
checkout's `subsystems/<tool>/current` for each tool the worktree has not installed itself. It can be
sourced from bash or zsh (`source bin/lib/env.sh`, or `eval "$(bin/get-path)"`).
`bin/test`, `bin/studio` and anything else that calls `ensure lein` or
`ensure java` run only on Java 25: if the `java` on PATH is another version,
they install the pinned JDK, and with `TOLGLOW_SYSTEM_TOOLS=1` they refuse
instead. They also point `JAVA_HOME` at that Java 25, because some `lein`
wrappers (Homebrew's) otherwise pick their own newest JDK. A bare `lein` typed
in a shell that has not loaded these tools is not covered (#1506).

New Tolglow code uses the companion Afterglow
control/runtime/render modules in both lanes. The pinned Afterglow is the
`checkouts/afterglow` submodule; `AFTERGLOW_ROOT` overrides the paired
source/dependency path, and `../afterglow` is the fallback for app-owned
workspaces. The canonical dependency and build manifest is `project.clj`.

JVM source is under `src/tolglow/`, with `src` and `resources` on the application
classpath. Focused test commands add `test` and `dev`, not the repository root.
The `:cljs` Lein profile isolates frontend dependencies and source paths; the
`:benchmark` profile also exposes the paired fork's developer references and
fixes the heap at 768 MiB. Shadow-cljs consumes `:cljs` directly.

```sh
cd /path/to/tolglow/checkouts/afterglow   # or an Afterglow worktree
./bin/test pure
./bin/test parity

cd /path/to/tolglow
./bin/test pure
./bin/test parity
lein check-requests
```

`lein check-requests` checks the archived request IDs and the format of their
issue links offline.

`bin/test` fails on invalid suite names, dependency/loading errors and test
failures. It never silently downgrades parity to pure. `lein test-pure` runs the
focused lane; plain `lein test` runs all discovered tests except the explicit
Docker selector. `lein test-parity` runs the named parity runner. The
runner source in each repository lists the namespaces actually selected.
“Pure” names the lane: it includes bounded executor and loopback HTTP tests in
addition to pure functions. It does not mean every test is free of local IO.
No real OLA service, lights, MIDI ports or controller hardware is activated.
Inside a clojure.test run, `recovery/default-directory` is a temporary
directory of the test JVM, so a test that starts a show without a recovery
directory never reads or rewrites the operator's own recovery files. QA
harnesses under `dev/` start their shows with `:recovery false` or a temporary
directory.

Dated checkpoint counts from November 2026 (per-module test totals, the
final integrated gates and the system-control replay transition) are in
[record #1275](https://github.com/tolgraven/tolglow/issues/1275). Current totals come from CI.

## CI lanes

`tests.yml` runs the full suite (what plain `lein test` runs) on Java 25, the
one supported JVM, split into three shards with
`lein run -m tolglow.test-runner N/3` (or `bin/test N/3`). Shards are balanced
by `dev/tolglow/test_timings.edn`; a namespace missing from it counts as two
seconds, so a stale file only costs balance. Pure and parity are subsets of the
full suite, so CI does not run them separately. Every runner mode prints the
slowest namespaces and tests; each shard uploads a `test-timings-*`
artifacts. To refresh the balance, merge those EDN maps into the timings file.
Each shard should finish in about five minutes; on 2026-12-07 the whole
workflow took 13 minutes against 18–23 before sharding (#1249).

A new push to a pull request cancels that PR's older run. Each PR merge to
master finishes its own run, so a merge never shows red only because the next
merge cancelled it.

The `studio` job was CI's longest (about 8.5 minutes). Its browser checks are
CPU-bound on the 4-core runner: running the card layout, shell, autopilot and
uberjar steps side by side took as long as running them in turn (#1320), so
they stay sequential. The card layout check runs instead in its own
`studio-cards` job beside `studio`; that job builds the release itself. Both
jobs restore the `.shadow-cljs` cache, which `studio` saves.

`apple-native.yml` builds one embedded-host Studio jar for the compiled macOS
show host and the embedded iOS host. The macOS link takes about an hour on a
7 GB hosted runner. Its `choose-mac` job lets tolgraven/tolglow-ci's host
watcher claim same-repository PRs and run `native/Packaging/qualify-compiled-mac`
on one of the operator's Macs (`local-mac/native-image` status). Unclaimed runs
fall back to the hosted package job. Apple native checks do not block merges.

`tests.yml`'s macOS `native` job works the same way: its `choose-mac` job offers
native-changing PRs and master pushes to the Macs (tolglow-ci lane
`tolglow-native-apps`, `local-mac/native-apps` status), and the hosted macos-15
job runs only when no Mac claims the commit within 90 s. A failure on the Mac
fails `choose-mac`; its log and simulator captures are in the private
tolglow-ci run. Public workflows never name a self-hosted runner. Repository
variables `LOCAL_MAC_NATIVE_IMAGE`, `LOCAL_MAC_NATIVE_APPS` and
`LOCAL_MAC_PREVIEW_GPU` set to `disabled` turn each offer off. New Macs join
with tolglow-ci's `bin/setup-mac`; naut is the first (Dec 2026).

`studio-qa.yml` runs every nightly Studio browser QA entry (`bin/studio-qa`)
on a hosted runner at 02:17 UTC, or chosen entries on workflow dispatch, and
uploads logs, screenshots and `report.json`; its step summary tables the
results. PRs only run `bin/studio-qa --check`, in `tests.yml`'s preview job.

Cross-repository CI must check out the reviewed new
Afterglow revision in every lane that consumes its APIs. A green old-master
fixture baseline cannot validate the new application.

To find flaky tests, run `bin/flake-report` (needs an authenticated `gh`). It
reads every failed job of `tests.yml`, earlier failed attempts of re-run
workflows included, and lists each failing JVM or ClojureScript test with its
failed-job count, last failure, branches and links. A failure is marked flaky
when the same job passed on the same commit. Jobs that failed without a test
failure (timeouts, build or setup errors) are listed with their last log lines.
`--days N`, `--branch master`, `--workflow <file>` and `--json` narrow or export
the report. Before chasing a listed test, check that its last failure is newer
than the latest change to it; a fixed flake stays in the window until it ages out.

## Studio browser QA scripts

`dev/studio/qa-manifest.mjs` lists every browser script under `dev/studio/`
and `test/studio/` and how it runs: a `dev/tolglow/qa/*` driver that starts its
own show and runs the script, a host that serves until stopped, or `manual`
with the reason it cannot run unattended yet (#1290). Build the optimized
Studio (`npm run studio:build`), then:

    bin/studio-qa                # every nightly entry, ~25 s each
    bin/studio-qa knobs timeline # chosen entries
    bin/studio-qa --check        # every script has an entry
    bin/studio-qa --list

Each entry gets a fresh JVM on a free port (one cached `lein classpath`), a
timeout and `target/studio-qa/<name>/log.txt`; the run writes
`target/studio-qa/report.json`. `CHROMIUM_PATH` names the browser. A new
browser script needs a manifest entry.

CI runs them nightly; see CI lanes.

## Dependency and loading policy

The parity helper reads dependencies/repository URLs from Afterglow's
`project.clj` with read-eval disabled. It does not eval the project, invoke
Leiningen plugins, build docs or initialize the app. Preserve exclusions when
converting coordinates. Keep the helper copies synchronized.

The original Beat Link `8.0.0-SNAPSHOT` was unavailable and the first tests used
an explicit stable `8.0.0` override. The current application `project.clj` now
also declares **8.0.0**, plus `thi.ng/color 1.5.1` and `thi.ng/math 0.3.2` required
by the merged fork. This is no longer merely a test-only substitution. DJ Link
hardware behavior is still unverified. Dependencies may require Maven Central
and Clojars downloads on first run; local proxy/cache configuration is not a
repository requirement or evidence of a public clean-cache run.

`tolglow.core` and `tolglow.live` now have explicit headless compatibility tests.
Loading/reloading `live` no longer installs its demo; `start-demo!` is explicit.
Those tests trap unexpected startup and exercise real functions. They do not
call the user's rig `activate-show`, start Processing sketches or open devices.
See [compatibility repairs](compatibility-progress.md) and the historical/current
[branch record](branch-compatibility.md).

## Coverage and limits

- **Legacy compatibility:** iterator/fixture expansion, sparse/fine offsets,
  parameter and color contracts, explicit show context, channels, rhythm,
  movement, fade/scenes, assigners and lifecycle. Preserve fork-specific behavior
  unless a documented new contract intentionally changes it.
- **Shared control:** validation, defaults/ranges, stable IDs/captured versions,
  monotonic publication, duplicate receipts, stale epoch/revision guards,
  source ownership, typed bindings/views and transport codecs.
- **Functional engine:** explicit state/context, deterministic ordered merging,
  real out-of-order worker completion, timed release, version reload and restart.
  Cancellation/deadline tests cover the owned executor. They do not prove that
  arbitrary user functions terminate or lack side effects.
- **Parity boundary:** preserved old source supplies feature/output oracles. The
  new runtime does not execute old closures through a compatibility adapter. The
  former bridge experiment and its tests have been removed; historical counts
  that included them are not the current suite count.
- **Device adapters:** independent sessions, held-cue release, stale callbacks,
  reconnect/handoff, palette acknowledgements/timeouts, owned scheduler and
  transport cleanup. Native Wayang/MIDI/OSC activation remains opt-in and was
  not performed in tests. Tethered Push 3 display routing also has a libusb
  recording backend and native-size raster replay. See [physical qualification](push-display-packaging.md#tethered-push-3).
  The early libusb start is tested with Afterglow's background start replaced, and
  with the real one pointed at a missing library. Tests never scan USB.
- **Authoring/integration:** deterministic definitions/compilation/composition,
  constrained seeded policy, schema-aware mappings, provider stream parsing,
  actual local HTTP cancellation/timeout and scripted tool calls against the
  real reducer. Agent wire replies are checked statically against Claude's
  structured-output limits and run from recorded provider replies into the owner
  ([agent wire form](agent-wire.md)); one live compile per provider remains a
  manual check at #862. Full Live-side clips, audio devices and external
  providers are not exercised by a protocol or loopback test.

The current re-frame app has actual browser evidence for cue/parameter control,
multitouch and cancellation, keyboard/long-press menus, real Neovim WASM edits and
publish, musical pause/resume, typed macro slots, fixture create/import/patch,
rig drag/keyboard edits and saved truss properties reaching WebGL uniforms.
Desktop, iPad-size and phone-size viewports were exercised. Viewport emulation
is not a physical iPad Safari test. A new Connections view is a subsequent gate.

Two manual Neovim gates need a production build (`npm run studio:build`) and a
capture-only host. `STUDIO_URL=<origin> node test/studio/bruvbox_browser.cjs`
checks the theme, the pinned cue buffer, versioned findings, reload/close/reopen,
remount and bounded state. `node dev/studio/code-cue-recovery-qa.mjs <origin>
<capture-dir>` edits a running cue invalidly in Neovim, through the pinned engine
with the host as validator and through the Definitions editor, and checks that the
running instance keeps its last good version until a valid edit replaces it. In the
Definitions editor it also checks the status at each step: selecting Neovim leaves it
clean, a publication reply survives the later delivery of the published text, and a
different edit marks the definition unpublished. Both
take `CHROMIUM_PATH`. Headless Chromium is not the packaged app's WKWebView,
Safari or a terminal Neovim.

The [GPU experiment](gpu-experiment.md) passed eight oracle cases/992 compared
components and nine lifecycle groups in Chromium 156 with **software SwiftShader**.
Reports state operation-specific tolerances and excluded JVM/browser/output
costs. Live bridge assets passed 15 Node tests with owned loopback HTTP and
injected LiveAPI. Neither test setup validates execution inside Ableton Live/Max.

## Benchmarks and replacement gates

Run `bin/profile-mover-shader 64 80` to compare shader movement with Afterglow's actual pan/tilt DMX output. Configuration, hardware selection and the optional byte-exact gate are documented in the [moving-head shader experiment](moving-head-shader.md).

[Retained benchmark reports](https://github.com/tolgraven/tolglow/issues/1232) distinguish the original
assignment/packing stage, the new CPU backend before/after optimization, and
software WebGL execution. Record workload, warmup, samples, environment, checksum,
allocation, p50/p95/p99 and excluded costs. Do not gate CI on noisy wall-clock
microbenchmarks or equate a stage result with a complete show deadline.

Before replacing each legacy family, capture representative deterministic
whole-frame traces and final DMX bytes for small rigs and 100/1,000/10,000-pixel
scenes. Compare RGBW, movement calibration/history, fine channels, kind ordering
and blending. Replay concurrent commands, duplicate input, graceful/forced
release, restart and invalid reload. Exercise stale workers and publication
failure without partial output. Verify external intent dispatch at its actual
boundary; the pure reducer alone cannot prove exactly-once IO.

Keep known defects visible and add behavioral regressions before fixes. Test
against independently specified outputs rather than mirrored implementation.
Device and visual acceptance still require physical Push captures, real iPad
Safari/phone interaction and measured performance under preview/output load.
