# Six-LFO publication cost under #912

## Apple M4 Pro evidence

The #973 guard passed the 2 ms capture-thread CPU p99.9 budget in every published M4 phase on OpenJDK 25.0.2. The guard's slowest shape was 8.268 ms at 70 BPM and 8.893 ms at 180 BPM. The corresponding baseline results were 4.280 ms and 9.107 ms. All cells published 24 results. At that sample count nearest-rank p99 is the maximum. Computing p95 requires the second-largest result, which the receipt does not give. Host idle was 58–69% before the measurement phases. The 5.8 ms publication budget remains open for #973. [M4 receipt](https://github.com/tolgraven/tolglow/issues/912#issuecomment-7362500179)

The hardware comparison used synthetic PCM. The #980 clock correction and physical audio-device timing have separate evidence. The confidence and clock-offset coverage is recorded under #973. [Correctness evidence](https://github.com/tolgraven/tolglow/pull/973)

## Paired Linux attribution

The trace used the M4 source pins, baseline `5558fc51beb82393f485ecb405d52826e2298025` and #973 `f5ca78a2c6180f47552ac0564874a3a09f3604e7`, with Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. Six cycle-mode LFOs used the stock 48 kHz delayed-synth fixture, 480-frame blocks and real pacing. The same production shape worker processed all arms. Both revisions ran in one shared Linux OpenJDK 21.0.13 JVM, with two effective processors and a 768 MiB heap maximum. The executor had a four-CPU quota. Its reported 1-minute load was 5.66 before the run and 3.22 afterward.

The trace separates elapsed time to first job entry, elapsed time behind earlier jobs, per-job CPU, and nested YIN CPU. The first span includes enqueue, wake, batch drain and ordering. The earlier-job span includes earlier worker callbacks and any off-CPU time. The final publication timestamp precedes the callback. Capture CPU, show commit, device I/O and driver timing fall outside the trace. Clock probes and the diagnostic callback affect the elapsed timings. [Worker source](https://github.com/tolgraven/tolglow/blob/f5ca78a2c6180f47552ac0564874a3a09f3604e7/src/tolglow/audio/shape_worker.clj#L21) [Run and raw samples](linux-trace.edn)

Every measured cell published 24 results. Repeated cells on the same revision and tempo produced identical status, frequency, confidence and shape arrays. Fixture low-confidence results remain in the trace. The guard changes the analysed tail, so each revision has its own result reference.

| BPM | Revision | Publication p95 across two cells (ms) | Publication p99 across two cells (ms) |
| --- | --- | --- | --- |
| 70 | Baseline | 36.387, 13.729 | 37.663, 13.989 |
| 70 | Guard | 16.909, 18.149 | 20.186, 18.821 |
| 180 | Baseline | 16.857, 9.434 | 18.043, 9.744 |
| 180 | Guard | 101.196, 39.941 | 102.148, 40.963 |

The final serial `:sub` job was slowest in all eight cells. Its own CPU use was 0.302–1.241 ms on those samples. In the 70 BPM guard's 20.186 ms tail, the worker entered its first job after 0.190 ms. Earlier jobs then consumed 16.727 ms elapsed and 6.055 ms of measured finish CPU. In the 180 BPM guard's 102.148 ms tail, the first-job delay was 25.707 ms and prior jobs accounted for 75.574 ms elapsed and 46.877 ms of measured finish CPU. These are Linux observations. The M4 receipt contains no equivalent per-job stages.

On the guard, full-band YIN took 6.853 ms median worker CPU at 70 BPM and 5.088 ms at 180 BPM. It accounted for 71% and 48% of measured finish CPU across the corresponding samples. The worker always completes this job third, so its work also sits on the path to the three later results. The two bass LFOs had identical sample arrays within every window. The second bass YIN call used just 0.022 and 0.029 ms median CPU at the two tempos. [YIN source](https://github.com/tolgraven/tolglow/blob/f5ca78a2c6180f47552ac0564874a3a09f3604e7/src/tolglow/audio/shape.clj#L175)

The first code-level candidate is the full-band search. Both pins compute all 1,600 lags before selecting the first qualifying local minimum. A narrowly scoped prototype could stop after evaluating the right neighbour of the first qualifying dip. It would retain the complete search and deepest-dip fallback when no dip qualifies, preserve tie behaviour, and compare the full extraction maps on the existing fixture sweep. The shared-bass repeat is too small to make the first latency target. A pinned Mac stage trace would establish which part of the actual hardware tail is exposed to a worker CPU change.

## Reproduce

Use the paired candidate development classpath and a Git checkout containing both source pins and the archived QA harness `6901c0808131b95a98b830dc3c56980b455f3d16`.

```bash
export TOLGLOW_ROOT="$PWD"
export AFTERGLOW_ROOT=/path/to/paired/afterglow
export LEIN_CLASSPATH="$(lein classpath)"
bash /path/to/this/artifact/run.sh > linux-trace.edn
```
