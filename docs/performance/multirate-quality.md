# Adaptive render quality

The show delivers DMX at 40 Hz. Presentation sampling can take a different
rate, and predictable effects may evaluate expensive endpoints less often than
their results are presented. A controller needs both time and output-error
measurements to choose a rate responsibly.

The ongoing quality lane owns replay, perceptual and discrete fidelity, timing
headroom, quality ceilings, and slow recovery after a pressured period. The
existing profiler owns spatial candidate pruning and GPU fusion. The viewport
renderer owns antialiasing. Shared live scheduling policy changes follow
measurements against a full-rate reference.

## Existing behavior

* Afterglow's keyframe runtime evaluates a future private clock, caches typed
  endpoints and interpolates native RGB, aim and other continuous attributes.
  Discrete assignments, emitted intents and stateful evaluations fall back to
  the live path. An artist can choose a musical interval and custom easing.
* The release host measures last-frame wall time and worker effect evaluation
  cost. Sustained pressure doubles one eligible effect's spacing. Quiet frames
  shrink spacing in steps. The current cadence cost estimates do not contain
  color, angular or transient-fidelity measurements.
* The cue-page sampler in Afterglow #71 and Tolglow #117 gives mounted visual
  sampling first claim on quality reduction. Window, page and device lifetime
  decide what presentation work exists. The lighting output cadence remains
  independent of pad presentation.
* The existing spatial-field adaptive benchmark verifies exact ArtDMX bytes for
  linear time terms. Its reference cannot reveal how sampled intervals alias a
  nonlinear pulse. The mover performance benchmark verifies layered transforms
  at full rate. This replay combines those two questions.

## Reproduce the measurement

Run both lanes against the same pinned Afterglow revision. The native run
requires a working OpenGL context. Each report includes the renderer, native
dispatches, deadline fallbacks, per-frame pulse and angular error, and wall
time. The command exits unsuccessfully on discrete shutter, cue lifecycle or
protected pulse divergence. It saves the EDN report before checking fidelity.

```sh
lein run -m tolglow.perf.multirate-quality target/quality/cpu.edn 1024 64 80 160 cpu
lein with-profile +native-gpu run -m tolglow.perf.multirate-quality target/quality/gl.edn 1024 64 80 160 native-gpu
```

The reference is an independent full-rate scalar CPU run. Each comparison uses
two show workers and the normal compact renderer, scheduler, ArtNet encoder and
capture sink. The patch contains 1,024 RGBW pixels and 64 moving heads. The
clock advances by 25 ms at 120 BPM. The first 80 frames warm up each runtime.
The next 160 span two 4/4 bars. They contain 16 one-frame flashes and 19
physical shutter transitions. A new single-shot cue launches every 17 frames.
The comparison reads final emitted RGB, the internal world-space target,
every universe byte, the shutter DMX byte, cue lifetime and effect intents.
A maximum raw byte error of 255 can come from rollover of the fine byte of a
16-bit movement channel. Angular and world-space errors quantify aiming.

Recorded results: [#1244](https://github.com/tolgraven/tolglow/issues/1244). Post new runs there as comments.

## Worker CPU cost of direct, endpoint and interpolated frames

```sh
lein run -m tolglow.perf.sampling-cost target/quality/sampling-cost.edn
```

The stage replay uses the JVM's per-thread CPU clock around each effect on
its rendering worker. An observer identifies actual endpoint evaluations.
Snapshot projection, DMX delivery, other threads and time spent descheduled
are outside this measurement. Enabling the same sampler observer in every
lane keeps its normal overhead in the measurement. The two workers render
a wash and 64-head aim program simultaneously. Frame output, endpoint
preparation and interpolation use the release implementations.

For each expression depth, the show runs at stride 1, 4, 4 and 1 in that order.
Each lane warms up for 40 frames and records 100. Both stride-four runs must
actually execute 25 endpoint frames and 75 interpolation frames per effect.
The report includes sample counts, medians, p95 and mean thread CPU for each
stage and the whole effect. Compare mean task CPU across the entire window
when predicting savings. Endpoint and interpolation frames have different costs.

## Continuous evidence

The existing master performance workflow retains `multirate-quality.edn` and
`transient-scheduling.edn` alongside the measured Tolglow and Afterglow commit IDs. It also stores the candidate’s worker-stage distributions in `sampling-cost.edn`.
A change to either replay or to the adaptive scheduler triggers the PR job. The
existing master push and weekly jobs use the same CPU replay. Manual revision
comparisons record both reports for each revision that contains their source.
Timing percentiles are recorded for comparison. The fidelity assertions use
frame-by-frame reference output and run independently of host speed.

[Master performance workflow](../../.github/workflows/performance.yml) ·
[Flash recovery experiment](../effect-keyframes.md#reproduce-the-transient-and-recovery-test)

## Aim error relative to a projected spot

```sh
lein run -m tolglow.perf.beam-fidelity target/quality/beam-fidelity.edn 0.25
```

A direction error of one degree is easy to see in a pencil beam. The same
angular error in a broad wash can leave its projected spot mostly in place.
This replay quantifies the displacement on a planar floor. Sixteen groups of
four moving heads sit six metres above the receiver. Within each group the
fixtures follow the same lateral orbit and phase. Their targets are either
0.7 or 6 metres below the lens, and their full beam angles are either 5° or
40°. The lens radius is 5 mm. The show emits a frame every 25 ms at 120 BPM.

Before reading the show, the replay sends six known pan and tilt values through
the paired Afterglow packer, including a pan fine slot in the next universe.
It checks the actual bytes and verifies the decoded angle input to within half
a code step. The report records the encoding, raw probe bytes and Afterglow Git
revision. At half and full travel these two verified packers emit the following
coarse/fine bytes.

| Afterglow revision | Half | Full | Decode to normalized travel |
| --- | --- | --- | --- |
| [`3fd49ef`](https://github.com/tolgraven/afterglow/commit/3fd49ef6877cac57dbc5f0e185fedd2dc7607f39) | `7F 80` | `FF 00` | `(255 × coarse + fine) / 65025` |
| [`68f87b2`](https://github.com/tolgraven/afterglow/commit/68f87b2bd58e67ca695631b05e7258c4bffac89c) | `80 00` | `FF FF` | `(256 × coarse + fine) / 65535` |

Afterglow applies the mount calibration, reconstructs the world
direction and intersects the lens cone with the floor. For every fixture and
frame, compare aim angle, angle as a fraction of the beam's half-angle, floor
displacement in metres, and displacement in units of the original projected
ellipse. An ellipse-relative distance of one places the candidate spot centre
on the reference spot boundary along that direction.

The EDN report includes two bars of reference and four-frame footprint traces
for one representative fixture in each group. The optional positive radius
budget selects the longest interval whose worst observed first-bar displacement
fits the given fraction. The report then shows its worst second-bar error.
This offline comparison uses the projected optical footprint and DMX commands.
Actuator latency and physical response require separate hardware measurements.

[Curvature assumptions and derivation](aim-curvature.md)
