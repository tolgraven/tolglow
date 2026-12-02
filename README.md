# Device-clock drift qualification for #912

- Archived Tolglow #922 at `6901c0808131b95a98b830dc3c56980b455f3d16`
  with Afterglow `c1e1e216f964eb74882ae6bc77d393f8455c13a9`.
- Master control Tolglow `dca3df24558867b5a1ac9644d0cb272db29fc6d1`
  with Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`.
- Linux, OpenJDK 21.0.13. The source snapshots use the project’s cached
  dependency JARs. PCM and host reads are deterministic. The tests open no
  physical input, playback, show, or output route.

`device-clock-qualification.clj` defines a ground-truth sample-rate curve.
It holds the clock at 0 ppm for 40 nominal seconds, ramps linearly to ±100 ppm
over 420 seconds, then holds through 600 seconds. Taking the integral of the
reciprocal of the rate gives the true host time of every sample. Sampled PCM
depends on that time. Transport remains fixed at 120 BPM in host time. Delivery
adds a fixed 4 ms and seeded uniform jitter up to 3 ms. Both snapshots receive
the same PCM definition and truth model through the real capture and shape
workers. The archive also runs with its device correction disabled via the
host-clock source mode to isolate the tail guard from the clock correction.

Master runs the slow device to completion but accumulates −35.003 ms of
timestamp error and yields 219 low-confidence cycle windows. The fast run
ends with `:capture-clock-skew` after 4,518 blocks, about 226 nominal seconds.
The later master revision `73449eb4` differs from the tested control only in
the Studio state-stream test.

| Archived source mode | Ramp endpoint | Maximum settled error | Residual timestamp slope | Cycle windows |
| --- | ---: | ---: | ---: | --- |
| Device correction | −100 ppm | 0.272 ms | −0.189 ppm | 300 `:ok` |
| Device correction | +100 ppm | 0.284 ms | −0.253 ppm | 299 `:ok` |
| Host mode with the same tail guard | −100 ppm | 35.003 ms | −100.010 ppm | 210 `:ok`, 89 `:low-confidence` |
| Host mode with the same tail guard | +100 ppm | 4.114 ms before abort | — | `:capture-clock-skew` after 4,518 blocks |

With device correction, both runs completed all 12,000 blocks. The final fit
reported −96.93 and +103.94 ppm, respectively. Confidence stayed above 0.971
and the reported pitch ranged from 82.411 to 82.651 Hz. Neither run re-anchored,
reset its waveform generation, or placed a block end after its delivery.

The archived pure tracker passed 9 tests and 87 assertions. A 512-frame
delivery period measured in host time with 480-frame capture blocks mapped
50 true ppm to 38.60 estimated ppm and 0.534 ms maximum settled timestamp
error in the simulation. The device-period control measured 49.998 ppm.
An arrival clamp jumped by 2.4 samples after the delivery delay changed
from 4 ms to 0.05 ms. The corrected end respected the 0.1 ms arrival margin,
while the tracker marked the block timing valid.
The original capture worker stopped with `Audio blocks must not overlap or
regress` when the same clamp occurred at block 6,038 on contiguous injected
PCM. The original six timing tests passed 98 assertions. The clamp case
extends their coverage.

`candidate-clamp.patch` is against archived #922. It treats an arrival clamp
that crosses the analyzer's backward half-sample tolerance as a discontinuity
for one block. It reinitializes sample analysis with the prior event sequence,
resets the waveform history, suppresses timing on the exceptional block and
drops the interrupted shape window. In the reproduced case capture finishes,
timing validity across blocks 6,037–6,039 is `[true false true]`, waveform
generation is `[1 2 2]`, and the next full window scores `:ok` at 0.99999
confidence. The clamped block still ends 0.1 ms before arrival.

This is an isolated clamp prototype. The archive itself refuses physical
device blocks above 1,024 frames while the base configuration accepts up to
16,384 frames. The full integration has to preserve the accepted settings.
Neither these deterministic tests nor the prototype qualifies a physical input.

## Reproduction

Run from the pinned checkout with its paired Afterglow directory. Substitute
the exact `evidence` path and run the master and archive commands on their
respective checkouts.

```sh
evidence=/path/to/tolglow-912-device-clock
java -cp "$(lein classpath)" clojure.main "$evidence/device-clock-qualification.clj" master "$evidence/master-ramp.edn"
java -cp "$(lein classpath)" clojure.main "$evidence/device-clock-qualification.clj" archive "$evidence/archive-ramp.edn"
java -cp "$(lein classpath)" clojure.main "$evidence/clock-laws.clj" "$evidence/clock-laws.edn"
java -cp "$(lein classpath)" clojure.main "$evidence/worker-clamp.clj" "$evidence/worker-clamp.edn" archive
lein test tolglow.qa.audio-lfo-timing-test
```

For the clamp correction test, apply `candidate-clamp.patch` to a disposable
checkout of the archive and run the probe with the `corrected` argument.

```sh
git apply "$evidence/candidate-clamp.patch"
java -cp "$(lein classpath)" clojure.main "$evidence/worker-clamp.clj" "$evidence/worker-clamp-corrected.edn" corrected
```

## Physical evidence

`NautInputClock.java` logs host read timing, consumed frames, available frames,
effective buffer size and the JavaSound position on one explicitly selected
input. It writes no PCM. Its source-launcher help was verified offline with
OpenJDK 21. The read-return cadence and latency floor require the physical
interface and driver. Measuring absolute timestamp error and true hardware
ppm also needs a separate clock reference. A position reported by JavaSound
may count software reads instead of device conversion, and cannot establish
that reference by itself.

## 16,384-frame candidate

The separate candidate `3e5e9ebf672797683c4149c441b51694e725200e` is based on
the guard head `f5ca78a2c6180f47552ac0564874a3a09f3604e7`. It preserves the
requested capture setting and the size passed to the source opener. Device
capture uses internal blocks of at most 1,024 frames and 50 ms. Host and file
capture preserve their existing processing block size. Status exposes the
actual device observation size at `[:metrics :clock-drift :block-frames]`.

Master accepted 1, 480, 1,024 and 16,384 frames in the capture worker at 8 and
48 kHz in both injected source modes. The corrected candidate passes these
same settings and exact frame totals, including the short final block. With
16,384 frames requested, the candidate used 400-frame observations at 8 kHz
and held the two ten-minute ramps within 0.272 and 0.284 ms. All 300/299 cycle
windows were `:ok`. Final drift estimates were −96.93 and +103.94 ppm and the
residual timestamp slopes were −0.189 and −0.253 ppm.

The candidate passed 66 focused tests and 705 assertions. These include the
capture worker, device range, clamp recovery, drift tracker, shape and waveform
tests. Use paired Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee` for the
candidate and master commands. The physical device cadence and processing cost
of the smaller observations remain open.

```sh
java -cp "$(lein classpath)" clojure.main "$evidence/max-block-check.clj" master "$evidence/master-block-contract.edn"
java -cp "$(lein classpath)" clojure.main "$evidence/max-block-check.clj" integration "$evidence/integration-block-contract.edn"
java -cp "$(lein classpath)" clojure.main "$evidence/capacity-ramp.clj" integration "$evidence/final-16384-ramp.edn" 16384
lein test tolglow.audio.capture-test tolglow.audio.device-clock-test tolglow.audio.drift-test tolglow.audio.shape-test tolglow.waveforms-test
```

## Independent review follow-up

The draft review verified the device clock correction at the public feature and stem onset boundary and found an EOF timing status regression after an arrival clamp. The [reproduction and raw receipts](review-e104fe6/README.md) cover both findings on the original draft and their correction at `e104fe62`.
