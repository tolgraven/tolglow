# Profiling the running show

`bin/profile-master` measures a deterministic mixed rig through the real engine,
renderer and ArtDMX encoder, then through `show/tick!`. It never opens a network
socket or physical output. Use an isolated paired checkout of current master:

```sh
AFTERGLOW_ROOT=../afterglow-performance bin/profile-master \
  --heads 100,1000,10000 --movers 0,8 --workers 1,2 \
  --warmup 40 --samples 120 --output /tmp/master-performance.edn
```

The launcher fixes the heap at 768 MiB and overrides the dependency with the
explicit Afterglow checkout. The report records both commits, CPU quota/model,
JVM/Clojure versions, JVM arguments and workload options. Run without other
builds or browser gates; keep every report, including unfavorable repeats.

For the dense 3D venue, select the sculpture layout. Ten thousand pixels and
twenty thousand pixels use the same twenty-four curved strands. Mounted heads
follow the time-varying target from pitched and rolled positions on a truss.
The benchmark compares both direct and independent output against the scalar
reference and captures every ArtDMX universe. [Dense venue measurements](performance/dense-venue.md)

Measure one and four overlapping native cue volumes, including emitted-beam
selection, with the [weighted venue profile](performance/weighted-venue.md).

The corpus includes spatial RGBW pixel color, beat-based attack/release, an
ordinary tween overlay, and optionally eight moving heads with aim, focus, zoom,
RGBW and physical dimmers. Fixtures cross universe boundaries. The pipeline
replays a captured frame and separately times engine evaluation, one mixed render,
selected preview projection and packet encoding. It compares serial mapping and
explicitly bounded pools. The host workload advances 25 ms ticks and submits a
changing master command every eight ticks; it includes command admission, clock
and middleware work, effects, packing, reactive publication and synchronous
ArtDMX capture. This host lane uses the same bounded worker executor as Studio.

Every warmup and measured frame is checked against the scalar compiler and
general renderer: full model and intents, every packet byte, and visible preview
fields (numeric tolerance `1e-9`). Checks run outside the timed interval.
Percentiles, maximum, frames over 25 ms, mean throughput, owner/worker allocated
bytes and GC counters are retained alongside individual observations. GC counters
span the measured loop, including oracle comparisons outside the timed samples.

The grid workload excludes scheduler wakeup jitter, independent output publication,
actual packet delivery, OLA/USB/fixture latency, browser or simulator work. It is
not a GPU benchmark. Render stage costs are present only in the pipeline lane;
the host lane deliberately times the real production tick without instrumentation.
One worker is serial effect execution with dispatch overhead; pipeline `:serial`
is direct `mapv` without dispatch.

## Connected Studio subscribers

`bin/profile-subscribers` runs the same changing show with zero, one and four
acknowledging clients. Each connected case also holds one slow client at its
initial, unacknowledged snapshot. It starts an owned loopback Jetty server and
real JVM WebSocket clients using production Transit encoding, projection and
delta preparation. Physical output remains an ArtDMX capture.

```sh
AFTERGLOW_ROOT=../afterglow-performance bin/profile-subscribers \
  --heads 1000,10000 --clients 0,1,4 --movers 8 --workers 2 \
  --warmup 40 --samples 120 --period-ms 25 --output /tmp/subscribers.edn
```

Every host tick still matches the scalar model, intents, all packet bytes and
selected preview values. Clients validate patch base tokens, reconstruct their
views and compare the final result to the actual production snapshot. The slow
client must receive exactly one message until it acknowledges, then reconstruct
the latest view. These are correctness gates, not timing thresholds.

The report separates host tick duration, initial hydration, commit-to-client
decode/apply latency, decoding time, delivery frequency, bytes and coalesced
frames. Initial hydration and slow-client catch-up are outside the measured
window; the final fast-client delivery drain is recorded separately and included
in allocation/GC totals. A small frame-commit timestamp watch performs no
projection or socket work. Wall-clock pacing avoids catch-up bursts; `period-ms`
changes that pacing only, while both oracle and measured shows advance a fixed
25 ms of logical time per tick.

Allocation covers all live JVM threads, including server and clients, oracle
comparisons and measurement instrumentation. It is not comparable to the isolated
profiler's owner/worker allocation. Retired threads whose allocation counters are
unavailable are counted explicitly. Snapshot preparation and delivery are
asynchronous, so their cost must not be inferred from host duration alone.

Each run records `:rig-targets` and `:visible-output-targets`: the current
production view includes all rig definitions but bounds live output to its first
16 targets. A 10,000-pixel workload therefore does **not** demonstrate streaming
every pixel's live state. Browser JavaScript/re-frame, rendering, remote network
latency and physical output are excluded. The retained delivery observations
describe JVM loopback subscribers, not measured iPad performance.

## Rotated moving heads and layered fades

`bin/profile-movers` constructs 64 or 128 independently placed and rotated RGBW
moving heads. Twenty-four real effects divide them into eight groups and three
competing priorities. Every head follows a distinct world-space target derived
from its placement and the captured musical beat. Effects launch in reverse
priority order, so launch order and worker completion cannot silently replace
the required priority order.

The launcher uses the Leiningen `:benchmark` profile and its explicit paired
Afterglow developer classpath. The independent geometry/DMX oracle lives in
`afterglow.bench-movement-reference`; the Tolglow fixture/effect corpus does not
implement another hardware renderer.

```sh
AFTERGLOW_ROOT=../afterglow-performance bin/profile-movers \
  --heads 64,128 --workers 1,2 --warmup 40 --samples 120 \
  --output /tmp/movers.edn
```

The layers affect aim, color, white, dimmer, focus and zoom. Repeated opacity
sequences include exact zero and one, rising and falling intermediate values,
all layers off and simultaneous mixtures. Each frame checks all heads, including
every target beyond the first 16. An independent matrix implementation converts
the blended world-space target into local pan/tilt, chooses calibrated pan wraps
using prior state, and verifies every coarse/fine and emitter channel byte,
including universe crossings. Its arithmetic and known-axis checks do not call
the renderer's private geometry functions. A scalar compiler/general-renderer
oracle additionally checks full model, intents, packets and preview. Frame
checksums and alpha combinations remain in the report.

Separate lanes measure direct serial execution, bounded workers and actual
headless show ticks. Host timing includes command enqueue/admission, the normal
frame pipeline, reactive publication and captured ArtDMX encoding. All-head
reference projection happens outside its timer. The advancing pipeline lane
includes all-head projection and preserves prior compact movement history.

A separate diagnostic pass instruments the renderer's geometry and per-fixture
packing boundaries, exposing aiming, remaining fixture packing/preview work and
render reduction/dispatch. Its nested per-fixture timers add overhead; use the
uninstrumented lanes for CPU frame-budget counts. Allocation includes result
extraction; GC includes checks outside frame timers. These measurements do not
include scheduler jitter, network delivery, a browser/GPU or physical fixtures,
and they do not prove real-time output deadlines.

## Keeping master under observation

The `Master show performance evidence` workflow runs on master pushes affecting
runtime/compiler/dependencies and accepts reusable/manual calls. GitHub schedules
only execute from the repository's default branch, currently `effects`. A minimal
`performance-schedule.yml` on that branch supplies the weekly/manual trigger and
calls the implementation on master; it contains no benchmark or application copy.
There is only one scheduled trigger. If the default branch moves to master, move
that trigger there too and remove the old copy.

Profiler changes also run on pull requests, measuring that exact PR head in an
independent runner before merge. These jobs retain the same oracle gates and
artifact-only timings and do not share a concurrency group with master runs.
Push runs check out the exact pushed master SHA. Scheduled/reusable calls check
out master, even though the caller's event SHA may belong to effects. Manual
calls default to Tolglow master and the immutable Afterglow revision pinned alongside the CI tests. An explicit Afterglow candidate can be selected for upstream comparisons. Each
run resolves both checkouts
once and records their immutable SHAs before running the matrix on Java 21. Raw
EDN and logs for both the complete show and connected subscriber matrices are
retained for 90 days, including failed runs. Oracle failures fail
the job; timings have no pass/fail threshold. Scheduled runs also run a separate upstream job against Afterglow master, with a distinct artifact name. To run that comparison manually, dispatch the workflow with `afterglow_ref=master`. Compare artifacts
only after checking their source and machine metadata.

On every merged change to the engine, compiler, renderer, host middleware or
output, fetch both explicit master refs and run the relevant corpus in a clean
paired checkout. For changes outside those paths, a small smoke run still checks
that the profiler can construct a real show:

```sh
AFTERGLOW_ROOT=../afterglow bin/profile-master \
  --heads 100 --movers 8 --warmup 2 --samples 3 --output /tmp/profile-smoke.edn
```

Use the full matrix before accepting an optimization. Compare identical options,
source revisions and machine configuration. Post the before/after summary, both
commits and the machine to the matching GitHub issue labelled `benchmark` (open a
new one if none fits) and attach or link the raw reports there; do not commit
results to the repository. Investigate p95/p99, allocations and complete
host ticks, not just favorable medians. Timing changes are evidence to investigate,
not portable pass/fail CI thresholds. Hardware output always remains injected.

The profiling task stays open while integration continues; each agent reports its
last measured commits and the next changed paths to recheck. A stopped agent does
not imply an ongoing background monitor. The command and retained reports are the
durable handoff for subsequent sessions.

## Matched Afterglow comparisons

Manual workflow dispatch accepts `tolglow_ref`, `afterglow_ref` and optional
`compare_afterglow_ref` / `compare_tolglow_ref`. Use branch/tag names or full
40-character commit SHAs. Supplying a baseline selects the matched suite before
any profile starts. The three passes run in candidate → baseline →
candidate-repeat order on one runner. Each uses fresh JVMs and the same
arguments, heap and correctness checks. The mixed show, subscriber and mover
matrices are required. Multirate quality, transient scheduling, compound layers
and pixel modifiers run when their workload exists at both Tolglow revisions.
The comparison report records exclusions.

## Core usage

`tolglow.perf.core-usage [workers ...]` plays the showcase timelines once per
effect worker count, with warm program caches and compiles on the owner. It
reports frame times and each thread group's share of CPU time (owner,
`afterglow-runtime` effect workers, observers; JIT and GC threads are not
visible),
and CPU over wall time as busy cores. Ticks run back to back, so that is a
saturated loop's core use, not a paced show's. Run it through `bench.yml` for
a quiet host.

`tolglow.perf.compile-warmup [play] [warm] [threads ...]` starts each showcase timeline on
a fresh runtime, ticking every 25 ms, and runs its compile tasks on one thread
or on a pool. It reports task counts and durations, when the queue drained
and the first two seconds of frame times, to estimate what more compile
threads would save. `play` starts the way `showcase/play!` does, with a
lead-in. `warm` runs the app's launch warm-up (`tolglow.warmup/run!`) before
the first pass, so the first pass shows how much of the cold start remains.

The CLI and Mac app entry points add the `:warm-up` module
(`application/with-warm-up`). Two seconds after startup it plays the showcase
timelines on throwaway runtimes, with no output, on a minimum-priority thread.
This brings the JIT to compiled code before the first real cue launches. Set
`:warm-up false` in the config to turn it off.

`tolglow.perf.launch-spikes [passes] [idle-ms]` plays each showcase timeline
with the options `show/start!` uses, on a 25 ms cadence after `idle-ms` of
idle frames, and lists each pass's slowest frames with the compiles the frame
owner ran inline and the effect instances over 4 ms (wall and thread CPU
time). A runtime built with `show/create-runtime` has no background compile
unless `:background-compile` is set, so every first launch compiles inline;
benchmarks of show frames need it on. Results: tolglow#1353.

## One benchmark on a quiet hosted runner

`.github/workflows/bench.yml` runs any `dev/` benchmark main alone on a fresh
GitHub-hosted runner and samples `/proc/loadavg` every five seconds, so a
quiet-host gate (load < 4) can be checked without an attended Mac. With
`baseline_ref` set, baseline and candidate alternate `repeats` times on the
same runner, each in a fresh JVM. `profile=jfr` records a JDK Flight
Recording of each run into the artifact, with stacks 1,024 frames deep so
deep lazy-sequence stacks still reach Tolglow and Afterglow frames. The
recording starts at JVM launch: filter samples by start time to leave out
namespace loading. Dispatch it with, for example:

```shell
gh api -X POST repos/tolgraven/tolglow/actions/workflows/bench.yml/dispatches \
  -f ref=master -f 'inputs[main]=tolglow.bench-reload-takeover' \
  -f 'inputs[args]=20 mixed background bursts' -f 'inputs[repeats]=3'
```

The `benchmark` profile fixes a 768 MB G1 heap, while the show host runs ZGC.
`gc=zgc` adds the `zgc` profile, which keeps the heap and switches to ZGC. A
revision without that profile runs G1 with a Lein warning. Spike measurements
should use `gc=zgc`, since G1's young pauses don't happen in the show.

`baseline_args` gives the baseline different arguments from `args`. To
measure an option of the benchmark itself, set `baseline_ref` to the same
revision, for example `args=play warm 1` against `baseline_args=play 1`.

To measure an unmerged Afterglow branch pushed to tolgraven/afterglow, set
`afterglow_ref` to it (a branch, tag or full sha) and
`baseline_ref` to the same Tolglow revision: the candidate's
`checkouts/afterglow` pin is swapped for that branch, and the baseline keeps
the pin. `*-afterglow-commit.txt` records the pinned gitlink, then the
commit that ran.

The job summary on the run page prints each report. The artifact holds each run's report, `runs.tsv` with the load before and after
each run, and `load.tsv`. Post results on the matching `benchmark` issue. A
hosted runner is not Naut: quote its CPU model and do not compare absolute
numbers across machines.

The comparison has a 40-minute job limit and a 37-minute deadline that includes
provisioning and dependency resolution. The remaining time is reserved for
upload. Ordinary single-revision runs keep the full suite, checkout rules and
25-minute job limit. Comparison runs have their own concurrency group.

The archive keeps the first candidate at its root, with `baseline/` and
`candidate-repeat/` for the additional arms. `comparison-report.md` lists the
immutable revisions, workload commands, provisioning and dependency timings,
and each arm's workload wall time. See `workload-wall-clock.tsv` for timestamps
and exit status, and the raw EDN for render and output timing measurements.

Either repository can supply a baseline independently. If only one comparison
ref is provided, the other repository stays at its candidate revision in every
pass. When both are provided, the baseline uses both baseline checkouts. Source
directories and output paths are explicit; the script never edits source or
switches a branch between measured passes. Compare workloads and runtime
dependencies too: older hosts may require a matching older Afterglow revision.

This supports investigating implementation changes without comparing unrelated
machines or silently changing the workload. Repeated tails and allocations still
need inspection: a single favorable median does not establish an improvement.
The workflow fails on oracle/test errors, never on a noisy timing threshold.

Subscriber reports also record a wall-clock `:measurement-window` around the
measured tick/fast-client-drain interval. Use that interval when inspecting a JFR
allocation recording. The process first runs a deliberately expensive scalar
oracle; including its allocations would incorrectly attribute oracle cost to
the production typed pipeline. JFR-weighted allocation samples locate candidate
code paths; they do not replace the recorded thread-allocation counters or an
uninstrumented matched timing run.

The [mixed lighting controls profile](performance/lighting-controls.md) measures calibrated source processing, output envelopes, budgeting and activity scoring on moving heads and a changing LED strip.
