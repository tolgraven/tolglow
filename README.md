# Reuse the distance to the shared lens rim

This experiment follows the [late-frame audit on Tolglow #387](https://github.com/tolgraven/tolglow/issues/387#issuecomment-7392743491). On that 2,048-pixel software capture, Tolglow’s spatial field advance was the largest measured child in 39 of the 45 late completed renders. The captured spans cover the spatial stage as a whole. A separate historical 20,000-pixel profile identified the radial beam query inside weighted field stacks. [Earlier stacks](https://github.com/tolgraven/tolglow/issues/387#issuecomment-7361713494)

Tolglow `53cedcb97cd3788ac2a018206875a45f604e67ac` with Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6` is the common base. The latter's spatial source also matches Afterglow `36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924` when this experiment began. The patch edits one branch in `radial-beam`. Its projected cone-side point can clamp to the plane of the lens and share the rim radius with the closest face point. The two gaps then call `Math.hypot` with the same radial component and opposite axial signs, up to signed zero. OpenJDK 21 takes the absolute value of both inputs before the calculation. Reusing the side gap preserves the strict `<` comparison and its existing side tie choice, then leaves support, the nearest point, weighting, clipping and occlusion on the original path. [Pinned beam source](https://github.com/tolgraven/afterglow/blob/b191f62a1a4f48bf97af9c85d461fa2254aa32e6/src/afterglow/spatial/beam.clj#L389-L434) · [OpenJDK 21.0.13 implementation](https://github.com/openjdk/jdk21u/blob/ba94eace682733f66e623c089bcafcf4a1b8e39c/src/java.base/share/classes/java/lang/FdLibm.java#L1973-L1981)

The earlier radial miss guard skipped both gaps for provable misses and ran both gaps on surviving rows. This change shares one calculation and also applies to positive-weight results. The prior weighted positional plateau test, Afterglow #121 range preparation, #202 hard fixture-origin membership and #206 typed fixture resolution concern different operations. [Archived miss guard](https://github.com/tolgraven/tolglow/blob/96e3632be506f3180dac275a6168fa74a94e34d2/docs/performance/weighted-radial-experiment/radial-miss.patch) · [Earlier weighted positional experiment](https://github.com/tolgraven/tolglow/blob/53cedcb97cd3788ac2a018206875a45f604e67ac/docs/performance/render-work-elimination.md#L164-L180)

[Exact Afterglow recovery commit](https://github.com/tolgraven/afterglow/commit/29c5ae8621e84356bd9a24b83510f2d487c183cc)

## Exact comparison

Fixed-clock replay ran the two radial implementations through separate hosts from the same initial scene. The show tick advanced by 25 ms with 2,048 RGBW pixels, 64 moving heads, eight washes and four moving fields. The replay moved the four fields and edited fixture placement halfway through. The two versions agreed on spatial fields, all 461 ordered spatial events, all 16 projected-white material blocks, 4,359,168 bytes of compact fields and masks, and all 288 ArtDMX packets. The packet-sequence SHA-256 was `a73a8ba1d1ca09b1b6e49e23e0da124bf97d8d193d5770f77d79bdf8cc5dd811`.

On the original path, 52,053 of 118,272 radial pairs (44.0%) reached the duplicate-distance case. Each permits skipping one `Math.hypot`. Of those pairs, 17,381 returned positive beam weight. These are instrumented operation counts from the 16 replay frames. The edge oracle matched raw returned numbers plus arguments to the distance and occlusion callbacks on 10,080 cases, including 2,880 duplicate-distance cases and 6,488 general-probe results. The focused spatial and HDR lane ran 68 tests and 1,144 assertions with zero failures.

From the pinned Tolglow checkout, set `AFTERGLOW_ROOT` to the pinned Afterglow checkout and set `archive` to this evidence directory. Apply `candidate.patch` to a separate Afterglow copy before running the comparison. The classpath still points at the baseline for this command. The check loads the patched radial solver from the specified file only.

```sh
cp=$(lein with-profile +benchmark classpath)
java -XX:ActiveProcessorCount=2 -Xmx550m -XX:TieredStopAtLevel=1 -XX:+UseG1GC \
  -Djava.awt.headless=true -cp "$AFTERGLOW_ROOT/test:$cp" clojure.main "$archive/check.clj" \
  "$candidate_afterglow/src/afterglow/spatial/beam.clj" parity.edn
```

## Bounded Linux timing comparison

Four fresh Linux OpenJDK 21.0.13 processes ran baseline, candidate, candidate, baseline on December 3. Each stepped the same software host for 80 warmup and 100 measured ticks with two effect workers and one field worker. The clock advanced 25 ms per tick. The 2,048-pixel rig, four moving fields, 64 movers, eight washes and halfway placement edit match the correctness harness. A single shared lock covered all four processes. Process checks immediately before and after each arm found no other compiler or JVM. The CPU quota was four logical processors across the cgroup. Each JVM reported two processors, used G1 with a 320–640 MiB heap, and ran with `-XX:TieredStopAtLevel=1`.

Spatial elapsed and owner CPU time the `tolglow.spatial/advance` call. Full-frame elapsed, CPU and allocation cover moving-field command submission, the fixed-clock host step, in-memory ArtDMX and receipt checks. Full CPU and allocated bytes sum the owner and two effect workers. Tick elapsed separately tracks `show/tick!` in the existing benchmark. Packet hashing takes place outside the measured interval. Each arm required 18 universes per tick and the same SHA-256 across all 1,800 packets. Throttled periods are cgroup totals taken around each process, including startup and warmup. Timings below are milliseconds except where marked.
Equal workloads and packet SHA-256 across 4 arms: 7dec58e272e1741082b0885b165f55bb6f027c6c32a94f812c7084fadccece34

| Arm | Spatial CPU p50 / p95 | Spatial wall p50 / p95 | Frame CPU p50 / p95 | Tick wall p50 / p95 | Full elapsed p50 / p95 | Full allocation p50 / p95 | Throttled periods |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| A0 | 20.527 / 34.147 | 20.553 / 35.812 | 44.461 / 78.820 | 43.785 / 78.061 | 43.879 / 78.371 | 9,358,520 / 9,594,552 | 3 |
| B1 | 19.540 / 27.845 | 19.613 / 31.687 | 42.974 / 55.472 | 41.291 / 62.364 | 41.371 / 62.474 | 9,360,576 / 9,594,696 | 2 |
| B2 | 19.448 / 24.820 | 19.558 / 36.782 | 43.153 / 55.247 | 41.639 / 68.636 | 41.779 / 68.742 | 9,358,384 / 9,594,168 | 16 |
| A2 | 21.278 / 44.751 | 21.272 / 47.453 | 47.381 / 97.109 | 45.716 / 99.060 | 45.822 / 99.298 | 9,359,880 / 9,594,400 | 4 |

Both candidate runs had lower median spatial CPU, full CPU and full elapsed time. Against the faster baseline, each saved about 1 ms at the median in spatial owner CPU and 1.3–1.5 ms in full CPU. Full allocation medians differed by at most 2,192 bytes out of roughly 9.36 MB. Full elapsed p95 was lower in both candidate runs and varied by 21 ms across the baselines. Spatial wall p95 exceeded the faster baseline on B2, which also saw 16 throttled periods. The fastest complete measured call was 36.209 ms. This bounded comparison supports a median CPU reduction on Linux C1. It leaves production JVM tiers, publisher scheduling and hardware cadence open. The exact source is retained on the recovery branch.

Reproduce the timed arms with `timing.clj` from one Tolglow checkout. Keep the baseline Afterglow checkout on the benchmark classpath. For B1 and B2, copy the patched `src/afterglow/spatial/beam.clj` to `afterglow/spatial/beam.clj` in an overlay directory and put that directory first on the classpath. Run fresh processes in A0, B1, B2, A2 order. Record the cgroup `cpu.stat` before and after each process if comparing throttling.

```sh
cp=$(lein with-profile +benchmark classpath)
opts=(-XX:ActiveProcessorCount=2 -Xms320m -Xmx640m -XX:TieredStopAtLevel=1 -XX:+UseG1GC -Djava.awt.headless=true)
java "${opts[@]}" -cp "$cp" clojure.main "$archive/timing.clj" A0.edn 80 100
java "${opts[@]}" -cp "$overlay:$cp" clojure.main "$archive/timing.clj" B1.edn 80 100
java "${opts[@]}" -cp "$overlay:$cp" clojure.main "$archive/timing.clj" B2.edn 80 100
java "${opts[@]}" -cp "$cp" clojure.main "$archive/timing.clj" A2.edn 80 100
```

The four EDNs contain individual observations, packet digests, JVM options and garbage-collector totals. `compare.py` uses `edn_format` and recomputes the reported percentiles from the raw samples. Run it on this evidence directory to verify the timing table and compare the packet digests.
