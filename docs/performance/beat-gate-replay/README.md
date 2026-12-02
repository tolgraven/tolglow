# Certified two-beat effect-field reuse

## Coverage on master

Tolglow #588 chooses one of two prepared typed Pulse endpoints using the live beat phase. It checks the canonical expression and range and sends other shapes through ordinary sampling. #606 merged as `989ac72f` and adds canonical Triangle reuse for boolean, keyword or string enum, and integer `0` to `1` destinations. Continuous or wider integer Triangle bindings still interpolate. Both paths retain plans by show, epoch, owner definition revision, waveform, destination schema and authored binding. The resolver still samples the actual launch or transport beat and meter. An audio-shaped live table replaces the evaluator at the current transport beat. [Pulse #588](https://github.com/tolgraven/tolglow/pull/588) · [Triangle #606](https://github.com/tolgraven/tolglow/pull/606)

The compiler also certifies certain literal RGB and white washes as time-invariant for automatic keyframes. That shares one native sample across forecast endpoints. Ordinary CPU groups can retain one exact set of pure inputs, including their actual clock values when consumed. A stopped clock can hit that cache. An advancing clock still rebuilds a group even when its output would repeat at another beat. The prior stationary or repeated-pose spatial prototype is recorded separately and the current weighted position and optical samplers still evaluate each query. [Literal wash #495](https://github.com/tolgraven/tolglow/pull/495) · [Positional replay archive](https://github.com/tolgraven/tolglow/issues/509#issuecomment-7150087144)

## Compiler probe

The development runner recognizes one exact expression, `floor(fract(absolute-beat / 2.0) + 0.5)`. The original IR evaluates that expression against the actual current or future clock. The compiler prepares two versions of the CPU field group with the gate replaced by the literal selected value. The prototype declines a group containing other clock reads, internally lowered parameter inputs, or a deferred backend. An unsupported numeric clock continues through the reference group.

Each branch goes through the existing show-owned pure binder. Current parameters are keyed by value, fixture positions are captured by the rig compiler and buffers are retained read-only. Each result is subject to the existing 8 MiB shared array bound. The fallback evaluator retains its existing behavior. The probe proves periodicity from expression structure. The ordinary owner provides the current and projected clocks and builds each forecast window.

The exact source pair is Tolglow `0dd041c592b7e0d1aaa726543d8d9d8a4244ef40` and Afterglow `a1f0a2951eb94ca6419162c439d09838dc0d5811`. Tolglow CI currently pins Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. The intervening files are Push 3 integration and tests. The probe lives in development tooling.

## Capture result

The show ran 128 world-position RGBW pixels through each arm. The direct and authored forecast lanes each matched 66 full model and intent frames between both typed paths, with 102 ArtDMX packets also matching the scalar compiler. The authored interval was 0.75 beats. The replay changed the live level and tempo, jumped forward on a controlled Link clock, moved fixture `p-0` to a different position and universe, stopped and resumed the selected clock, changed master and blackout, then restarted the owner, relaunched and released the cue. The owner retired all retained bindings at restart and release.

| Lane | Ordinary numeric field builds | Reuse field builds | Actual future gate queries | Matched packets |
| --- | ---: | ---: | ---: | ---: |
| Direct | 57 | 7 | 0 | 102 |
| Authored forecast | 15 | 7 | 8 | 102 |

The parameter edit rebuilt the direct high branch at beat 1.50 and the forecast low branch at beat 2.25. Both saw the new level of 0.35. The forward phase change selected high at actual beat 5.20 and forecast beat 5.95. The repatch sampled high at the current 5.4325 and low at the projected 6.1825, rebuilding both arrays for the changed rig before publication.

Builds count completed numeric batch evaluator calls across the whole scripted lane. They measure avoided compiler work. The forecast still uses the normal keyframe sampler and interpolation, and the compiler probe sees each projected clock independently. The replay checks capture correctness. Parameter-sampler timing, allocation and a representative paced-show comparison remain separate work. The raw reverse beat injection was refused by the current owner in the baseline. The final receipt uses the supported forward phase change and tests epoch invalidation independently. [Capture receipt](capture.edn)

## Reproduction

Use detached adjacent checkouts of this Tolglow commit and the Afterglow master revision above. From Tolglow, run:

```sh
AFTERGLOW_ROOT=../afterglow lein with-profile +benchmark run -m tolglow.perf.beat-gate-replay 128
```

Each lane runs the normal typed show, the opt-in typed experiment and the scalar reference at the same sample points. The collector reports field builds and the number of actual future queries separately from complete captured frames. It does not measure timings or claim physical-machine throughput. The run uses the real show owner and an in-memory ArtDMX sink. Network, hardware and Studio are outside this comparison.
