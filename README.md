# Adaptive keyframes in the scheduled show

Tolglow `906e5eb0b26084516f75ec7b78ebbac9513901fe` and Afterglow `6545eb4569af7c72910a4476627d8614b8c4ba4b`. The probe starts the 40 Hz show with `tolglow.show/start!`, two regular effect workers and the default adaptive policy. It leaves the scheduler, clocks and governor in control. The sink encodes real ArtDMX packets in memory without opening devices or sockets.

## Default-tier capture on shared Linux

The [raw receipt](mixed-default-contended.edn.gz) covers the first 440 slots of the shipped keyframe admission workload with 4,096 RGBW pixels and 128 moving heads. It uses Java 21.0.13, ordinary tiered compilation, a 768 MiB Serial GC heap and two JVM-visible processors. The shared host was running other builds. The wall time is observed contention and does not establish throughput for another host.

| Effect | Actual applied interval | Completed render outcomes | Full sampler calls |
| --- | --- | --- | ---: |
| Spatial RGB wash | 50, 100, then 200 ms | 3 direct, 27 two-call endpoints, 10 interpolated | 57 |
| Shared aim | Direct | 40 direct | 40 |
| Pulse | Direct | 40 direct | 40 |

The wash really did interpolate. The 50 ms window opened at slot 158 and ended at show time 7,158.596 ms. The next completed source targeted slot 173 at 7,483.592 ms, after that endpoint. It used two full samples again. Many source renders crossed a window boundary this way. This capture saved sampler calls on individual renders and still used 57 wash samples across 40 completions. The simpler shared aim was eligible and remained at full rate. The pulse sampled every completed source because the governor protected its time-dependent edge.

The first endpoint opened a new window. The other **26** sampled endpoints started strictly after the prior target. Two of those 26 also changed the requested stride. At 25 openings the prior target was at least 24.9979 ms old. Seven were at least one full requested interval past the target. Slot 174 was 1.643 μs beyond its target even though the preceding producer slot was adjacent. There were zero tempo, meter, play-state, instance-phase or instance identity changes in these openings. This wash has no authored parameters or declared variable dependencies, and the run had no accepted edits, repatch, reload or transport rebase.

Afterglow already uses the previous exact target when the next origin clock equals that target and the prior inputs match. It retains the established target grid on a delayed render and samples the real current origin when the prior target is in the past. At slot 231 the old target was 875.004 ms behind and its red value was 0.014000 away from the current origin in native color. Reusing that stale value would change the recorded look. Even the adjacent-slot case sampled a slightly different value. No reuse rule or clock change was evaluated for approximate matches or extrapolation. [Rollover implementation](https://github.com/tolgraven/afterglow/blob/6545eb4569af7c72910a4476627d8614b8c4ba4b/src/afterglow/runtime/keyframes.clj#L239) · [Scheduled clock translation](https://github.com/tolgraven/tolglow/blob/906e5eb0b26084516f75ec7b78ebbac9513901fe/src/tolglow/show.clj#L3619)

On slot 247, the `pixel-1` wash red component blended from **0.717738250** at beat **18.6171943** toward **0.720938250** at beat **19.0171943**. The render target was beat **18.6671942**. Progress **0.12499982** produced **0.718138249** without a sampler call. Those values are native linear RGB, before fixture composition and DMX quantization. The output publisher separately used its direct presentation policy.

All 40 completed pulse frames matched the authored phase formula. Six were lit. There were 215 active sink deliveries joined to the measured producer frames and all joined pulse and shutter bytes matched their source. The pilot posted absolute shutter beats after startup and the schedule rejected the batch, so this arm did not exercise shutter transitions. The follow-up uses relative beats.

On the 38 completed source renders after the first three seconds, median producer-thread CPU was **16.44 ms** total, **9.72 ms** resolving fixture outputs and **1.26 ms** inside the effect engine on that thread. Effect worker CPU is outside the engine owner number. Producer start-to-ready wall time was **104.85 ms** median. Sixteen of 40 completions met their own deadline, and the sender made 274 handoffs in the 440 measured slots, including ten current-source and 215 joined active sends. All handoffs in the raw report encoded 35 universes.

## Follow-up with shutter events and Showcase

Three new show runtimes started in one C1-only Java 21.0.13 process. The C1 run was a functional repeat under a different JIT and host load. The workload order was the mixed RGBW and mover show, the named Showcase, then the weighted venue. [Follow-up summary](follow-up-summary.edn) · [Run and test log](c1-run.log)

In the [mixed show](mixed-c1.edn.gz), the wash made **132 sampler calls in 241 renders**. There were 3 direct renders, 65 endpoint renders and 173 zero-call blends. The two 50 ms windows requested for the shared aim both rendered endpoints. That effect made **243 calls in 241 renders**. Pulse and shutter stayed at one call per active render. All four posted shutters fired. The 29 lit pulse sources and 27 open shutter sources matched the pulse phase and shutter instance state on all 241 completed source frames. The capture joined 423 active sink deliveries with zero witnessed pulse or shutter byte mismatches, including 23 lit pulse deliveries and 53 open shutter deliveries. Those are delivery counts and include held sources. Median producer-thread CPU was 13.94 ms total, 9.00 ms for output resolution and 0.84 ms in the effect engine owner.

In the [129-fixture Showcase](showcase-c1.edn.gz), three effects received longer intervals. Aurora received 50 ms and produced one zero-call interpolation alongside five endpoint renders. Wash tide received 50 ms and produced two endpoints. Bloom halo received 50 and 100 ms and produced five endpoints. Aurora used 174 sampler calls in 170 source renders, Wash tide 172 in 170, and Bloom halo 38 in 33. At Showcase slot 320 the Aurora prediction origin was beat 16.9878308, the endpoint was beat 17.0944975, and the evaluated show target was beat 17.0944948, giving progress 0.999975. The Aurora witness contains timing and calls. The mixed wash witness contains actual native color values. The Showcase player reported no rejected or missed scheduled actions in the observed portion.

The [weighted venue arm](weighted-c1.edn.gz) produced four source completions and none reached the sink as active output. It did not qualify a new literal-reuse example. The archived Airie evidence below supplies the literal case. All 18 focused reporting and weighted-capture tests passed, totaling 139 assertions.

## A reporting correction

The archived 20,000-pixel Airie result marked all 87 observations for each of two literal washes as interpolated and counted zero sampler calls for each. The literal implementation retained the same native contribution at origin, target and result. The focused regression first reproduced the old label in both the per-frame record and the aggregate. The proposed reporting change gives those rows their own `:constant-reused` outcome. [Airie capture](https://github.com/tolgraven/tolglow/blob/70cfd612d1adebb334dddede875f15a0b3c0e390/cadence/integrated-preview-ec569ed0/weighted-summary.log) · [Draft PR](https://github.com/tolgraven/tolglow/pull/1179)

## Reproduce

Set `TOLGLOW_REPO` and `AFTERGLOW_REPO` to local Git checkouts containing the pinned revisions. Use a machine with `/dev/shm`, Java 21, Leiningen 2.13.1 and the cached paired benchmark dependencies. The run script uses an optional `TOLGLOW_BENCHMARK_CLASSPATH` file containing the cached benchmark classpath. When this is absent, it calls Leiningen. Script arguments are scenario, pixel count, output slots and an output suffix. The Showcase scenario uses its own 129-fixture rig.

```sh
CAPTURE_SCRIPT="$PWD/capture-contended.clj" ./run.sh mixed 4096 440 default-contended
PROBE_JIT_MODE=c1 ./run.sh mixed 4096 640 c1 showcase 0 920 c1 weighted 4096 440 c1
```

Run `clojure.main summarize.clj mixed-default-contended.edn.gz` with Clojure 1.12.7 on the Java classpath. The reports retain complete scheduler, worker-counter and in-memory packet receipts and only the selected native field witnesses. Playback observations stop before the final safety idle output. There is no physical fixture, Studio Room, audio processing, OLA or network timing in this capture.
