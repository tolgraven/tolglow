# Audio clock and live cue qualification

The capture and shape workers processed a generated 82.5 Hz synth tail in 400-frame blocks at 8 kHz, with 4 ms delivery latency and up to 3 ms of seeded jitter. Each in-range source ran for ten minutes of simulated audio. Settled error is the worst absolute block-end timestamp error from 20 seconds to the end of the run.

| Injected clock rate | Estimated rate | Worst settled error | Accepted pitch windows |
| --- | --- | --- | --- |
| 100 ppm slow | 100.20 ppm slow | 0.300 ms rounded | 299 of 299 |
| 100 ppm fast | 100.74 ppm fast | 0.284 ms | 299 of 299 |
| 1,000 ppm slow | 991.45 ppm slow | 4.210 ms | 2 before the worker ended with invalid timing |

The final corrections were +60.063 ms and −59.952 ms in the two ten-minute runs. Each ended with valid timing and produced 299 accepted windows. The third source was outside the configured ±250 ppm range and ended in `:out-of-bound`.

## Live cue

A locally scheduled 180 BPM show bound the Breathe cue’s level to a one-beat audio LFO. Two LFOs used the same generated PCM with different silence policies, Hold and Release. The probe checked the saved target, waveform version, morph start, duration and history at each new extraction. It sampled the bound parameter using the running model at the same beat as the waveform reference. New shape targets can arrive while a morph is already in progress.

The guitar run on #973 observed a played chord with confidence 0.791. Both LFOs retained their target on that extraction. During sustained silence the Hold policy retained the shape and the Release policy targeted the low rest value. Both accepted later played windows. Across 615 sampled owner frames, the resolved level agreed exactly with the shape sampled at the transport beat. These observations concern the owner and parameter resolver. No physical lights or sound device were used.

On the combined tree, the delayed-synth run placed the transport 30 ms ahead of the passage at 180 BPM. A valid window was followed by a low-confidence window while both LFOs still had an active target. Neither changed its waveform version at that transition. The policies diverged on genuine silence and accepted the played signal again after unmute. The bound level agreed with the phase-sampled waveform on all 738 sampled owner frames. The first, shorter observation ended before the next qualifying bar after unmute. The repeat included a complete subsequent passage cycle.

The seven combined audio suites passed 77 tests and 1,123 assertions.

## Reproduce

The exact combined source is commit `b96abf86113e372d8dd25c67d82bb541ae0f6438`, tree `d861b19abc1f907857a311dfc007b765573fef2f`. It combines master `7d204bba45`, #973 `e27491d`, #980 `e305621`, #1001 `93d9a7a` and #1017 `8c26982`. The only merge conflict was a test namespace list. The combined list keeps the device-clock, drift and agent-observation suites. The evidence branch retains the exact combined commit as a parent.

Set `AFTERGLOW_ROOT` to an Afterglow checkout at `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`. Set `$report` to the absolute path of this directory in the evidence checkout. From the combined Tolglow source checkout run

```sh
lein trampoline run -m clojure.main "$report/test-stack.clj"
lein trampoline run -m clojure.main "$report/worker-drift.clj" "$report/../offset-sweep-2026-12-03/worker_fixture.clj"
lein trampoline run -m clojure.main "$report/playing-hold.clj" delay-synth
```

To repeat the guitar probe, use Tolglow `e27491dab30c0dd8bd009a2534d59b505a1919a1` with the same Afterglow dependency and pass `guitar-phrase` in place of `delay-synth`. Scheduling affects which owner frames a polling probe observes. The frame count is descriptive. These probes measure owner state and parameter resolution. They do not measure display presentation or DMX publication deadlines.
