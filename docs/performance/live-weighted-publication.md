# Live publication in the weighted venue

This probe starts a real Tolglow show at 40 Hz with two effect workers. The
renderer and the independent physical publisher run on their production clock.
The transport encodes ArtDMX datagrams into memory. It measures delivery
through the driver and encoder. Network transmission, fixture electronics
and the browser preview are outside this run.

The default rig combines 20,000 RGBW pixels, 64 moving heads, eight opaque
washes, the mixed chart projection and four moving volumes. The fixture poses,
UV placement, wash priorities, chart material and volume falloff match the Mac
benchmark kit. Position- and beam-based membership are both active. The Mac
report advanced a synthetic clock after the preceding render. This probe keeps
the physical clock advancing when a render overruns. [Mac rig and original measurements](macbook-air.md)

## Reproduce a session

Run from the checked-out Tolglow project with the paired Afterglow checkout
in the sibling directory. The optional arguments are pixel count, warmup slots
and measured slots. At 40 Hz the default 240 measured slots last six seconds.

```sh
AFTERGLOW_ROOT=../afterglow lein with-profile +benchmark run \
  -m tolglow.perf.weighted-live target/live-weighted-venue.edn 20000 160 240
```

The show splits field sampling for this patch across its workers by default.
Add `-Dtolglow.spatial.workers=1` to `JVM_OPTS` to record the serial path on
the same revision, or another count to bound the workers. The JVM needs more
than two available processors for the default to split. The report's `:rig`
entry records the effective `:spatial-sampling` settings. No comparison of the
two paths has been recorded here yet.

From a REPL loaded with the benchmark profile, call
`(tolglow.perf.weighted-live/capture {:pixels 20000 :warmup 160 :slots 240})`.
The result includes both source revisions. Show startup supplies its default
adaptive keyframes. A separate control source computes the four positions for
the estimated next slot and sends public cue parameter commands. It waits for
all four receipts before admitting a new set. The recorded pose at each
completed render shows what the renderer actually received. Eight named washes
remain active alongside the original spatial color, gain, accent and movement
cues.

## Read the result

- `:nominal-slots` counts clock opportunities. `:completed-renders` counts
  renders that produced a ready timestamp. `:complete-within-25-ms` counts
  those taking at most one frame period from render start to output ready.
  `:ready-for-deadline` counts renders ready by their individual target.
- `:source-counts` distinguishes current delivery, repeated held output,
  newly delivered older source, initial idle output and delivery after slot
  expiry. Each admitted record has a monotonic driver-entry timestamp, an
  ArtDMX handoff timestamp after encoding, and a return timestamp. Skipped
  renders, missing publisher records and explicit pre-send expiry are separate
  counts. An absent publisher record does not establish its cause.
- `:sink-gap-ms` includes the preceding warmup handoff where available.
  `:lower-source-age-at-sink-p95-ms` measures input age through the memory
  transport. The driver retains a nonzero RGBW pixel witness and a checksum of
  the captured coarse and fine pan/tilt bytes across all 64 heads. Every non-idle
  delivery must contain all 158 expected universes on the full rig, with enough
  bytes to address each patched RGBW pixel and moving head. Missing, unexpected
  or short universes are recorded. Each receipt also retains the first head’s
  four actual pan/tilt bytes.
- `:effect-sampling` counts actual direct, future endpoint, interpolated and
  constant-reuse instance frames. A certified literal with no sampler call
  reports `:constant-reused` when the origin, target and result are the same
  retained native output. Each render carries its per-instance call count, and
  `:worker-calls` totals those observations by registered effect. The four
  committed pose counts, rejected controls and faulted instances reveal an
  inactive workload. `:show-output-exercised?` requires delivered pixel light,
  changing delivered aim, complete universe coverage, changes to all four
  volume positions and zero recorded instance faults.
- Allocation is JVM-wide over the recorded start/end sample, including
  controls, packing and observation. CPU time is process-wide. Collector time
  uses JVM management counters. These counters cannot assign cost to an
  individual effect. The observer checks packet bytes before returning from
  the sink, so the sender's return includes that inspection.

The final safety blackout runs after the scheduler drains and after the capture
is frozen. Deadline misses remain in the report. The dedicated Linux run,
slot-by-slot diagram and downloadable raw output are linked from
[the live publication qualification](https://github.com/tolgraven/tolglow/pull/192).

### Inspect individual producer renders offline

Read an existing capture to rank its slowest completed renders. The optional
number sets how many rows to show and defaults to five.

```sh
lein with-profile +benchmark run -m tolglow.perf.weighted-live.report \
  target/live-weighted-venue.edn 5
```

This command only reads the EDN. Start, ready and target are timestamps on the
capture's monotonic clock in milliseconds. The ranking uses elapsed time from
start to ready, and includes only renders targeting the measured slot range.
The report lists any recorded missed producer wakes in that range and flags
when a missed target or its observed wake falls inside a listed render interval.
A recorded wake lag measures scheduling delay at the start of an attempt.

Current and held counts describe publisher slots in the measured window. The
publisher may deliver an earlier frame at a listed render's target. The separate
source line follows deliveries with the render's own target time, including
repeats and any deliveries in the recorded tail after the measured window.

The report shows same-slot stage wall and thread CPU times when the capture
contains them. Stage spans can overlap. The JVM's process CPU and collector
counters cover the whole measurement window. Per-render GC overlap stays
unknown unless that capture contains validated JFR pause receipts.

### Capture producer stage timing

Run the weighted rig in a dedicated benchmark JVM with Clojure direct linking
off. Add `--producer-stages` to collect wall and calling-thread CPU receipts.

```sh
AFTERGLOW_ROOT=../afterglow lein with-profile +benchmark run \
  -m tolglow.perf.weighted-live target/live-weighted-stages.edn 20000 160 240 \
  --producer-stages
lein with-profile +benchmark run -m tolglow.perf.weighted-live.report \
  target/live-weighted-stages.edn 5
```

The saved `:frame-stage-receipts` join to `:renders` by `:frame :slot` and
cover attempted renders in the measured slot range. `:producer` wraps the
whole `render-slot!` call, including `:render-frame` and scheduler `:complete`.
The render-frame interval contains `:spatial`, `:engine` and `:resolve-frame`.
Some stages can run more than once in a slot. Each receipt has `:start-ns`
and `:end-ns` on the capture's monotonic clock, a `:thread-id`, and an
`:outcome`. CPU durations come from the calling producer thread and are
omitted when the JVM cannot supply them. Worker computation and time spent
waiting contribute to elapsed wall time. A difference between wall and CPU
time alone cannot identify the cause of the wait.

The CLI saves the EDN before checking that each ready measured render has
all six returned stages. The default capture omits the stage receipts. This
option can accompany `--gc-pauses` or `--native-material-timing-ms`. In a
combined native capture, both sets of spans use the same capture clock. Keep
instrumented captures separate from uninstrumented throughput comparisons.
[Naut reference diagnostic](https://github.com/tolgraven/tolglow/issues/387#issuecomment-7388116068)

### Capture GC pauses in a separate benchmark JVM

On HotSpot, capture with the regular JFR monotonic clock and no other Flight
Recording active. The default capture skips this instrumentation.

```sh
JAVA_TOOL_OPTIONS="${JAVA_TOOL_OPTIONS:-} -XX:+UnlockExperimentalVMOptions -XX:-UseFastUnorderedTimeStamps" \
  lein with-profile +benchmark run -m tolglow.perf.weighted-live \
  target/live-weighted-pauses.edn 20000 160 240 --gc-pauses
lein with-profile +benchmark run -m tolglow.perf.weighted-live.report \
  target/live-weighted-pauses.edn 5
```

The capture records top-level `jdk.GCPhasePause` events from that JVM. It
excludes nested pause phases, concurrent GC work, and whole-collection
intervals. JFR clock markers bracket the run, and the saved clock record
holds the overlap of their possible offsets and the covered time range. The
join requires the regular HotSpot monotonic clock, one complete JFR 2.x chunk
at a 1 GHz tick rate, consistent clock brackets with an offset range at most
one millisecond wide, and no recorded buffer loss. Unavailable instrumentation
leaves the ordinary capture usable and reports the reason for unknown overlap.
[JDK event definitions](https://github.com/openjdk/jdk21u/blob/master/src/hotspot/share/jfr/metadata/metadata.xml)

The report intersects the union of possible pause intervals with each render's
actual start-to-ready interval. It rounds the lower bound down and the upper
bound up. A range describes overlap with recorded stop-the-world pauses. It
does not measure how much CPU the producer used or establish the cause of the
remaining wall time. JFR changes the measurement setup. Keep these diagnostic
captures separate from an uninstrumented performance comparison.

## Native material timing

Run the opt-in capture in a dedicated JVM with the `native-gpu` and `benchmark`
profiles. On Airie, use the same JVM settings for any repeat and record the
actual renderer and driver from `:native-material-session`. This command keeps
moving-head geometry on the CPU and sends ArtDMX to the in-memory sink.

```sh
AFTERGLOW_ROOT=../afterglow lein with-profile +native-gpu,+benchmark run \
  -m tolglow.perf.weighted-live target/native-material-timing.edn 20000 160 240 \
  --native-material-timing-ms 60000
```

The final option sets a diagnostic time budget for native results. The show and
publisher still run on the 25 ms slot grid. Use the normal command above for
the CPU capture. The timing command saves its report before checking that the
show exercised complete lit and moving output and that it recorded native
draws and at least one returned wait joined to a ready render in the measured
window. A returned wait can still miss the compute deadline and trigger CPU
fallback.

`:native-material-timing` joins `:frames` to `:renders` by `:slot`. Every span
has monotonic `:start-ns` and `:end-ns` values and an `:outcome`. The
`:clock` value is `:monotonic-nanos` for the standalone native command, and
`:capture-monotonic-nanos` when the stage option supplies the capture clock. The
`:render-slot` span contains each `:deferred-materials` pass. Within each pass,
`:native-submit` measures the caller's submission and `:native-await` measures
the caller's `Future.get`. Use `:material-pass` and `:job` to match their
intervals. A rejected submission may have no wait. A timed-out wait ends when
the caller resumes. The GPU job may still be running.

The wait includes time in the native queue, worker execution, GPU fence and
readback, and worker-side output preparation. Compute exclusive time per
slot by subtracting the nested waits before aggregating percentiles. Use the
scheduler's ready render count as the denominator for producer timing and
nominal slots for publication cadence. Native session totals also cover
warmup. [Producer measurement question](https://github.com/tolgraven/tolglow/issues/387#issuecomment-7378783228)
