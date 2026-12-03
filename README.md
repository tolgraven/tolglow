# Fixture output resolution in the 2,048-pixel weighted rig

This Linux software capture measures the same 2,048 RGBW pixels, 64 moving heads, eight washes, mixed UV material and four moving volume cues as [Tolglow #1118](https://github.com/tolgraven/tolglow/pull/1118). It used Tolglow `53cedcb97cd3788ac2a018206875a45f604e67ac` and Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. OpenJDK 21.0.13 ran G1 at C1 with two reported processors and a 320–640 MiB heap. There were two effect workers, 160 warmup slots and 240 measured slots at 40 Hz. ArtDMX went to an in-memory sink.

The #1118 `:resolve-frame` label times the function returned by `afterglow.render.compute/frame-renderer`. The options and arguments are already built when it starts. Tolglow’s position hold and contribution assembly precede the call. Lighting finishing and publication follow it. The timed call can include evaluation of deferred fields and GPU work. This run had no compute owner and the deferred field observer took 0.011 ms at the median.

| Inclusive span | Wall p50 (ms) | Producer CPU p50 (ms) | Producer CPU p95 (ms) | Producer allocation p50 (bytes) |
| --- | ---: | ---: | ---: | ---: |
| Compute callable | 15.748 | 15.737 | 22.785 | 3,672,128 |
| Resolve ordered contributions | 15.720 | 15.709 | 21.087 | 3,670,488 |
| Mixed target reduction and packing | 12.567 | 12.568 | 16.912 | 3,297,712 |
| Merge typed rows for general targets | 6.139 | 6.146 | 8.562 | 2,080,064 |
| Merge dense typed batches | 3.124 | 3.129 | 4.165 | 34,584 |
| Pack mixed output and compact fields | 2.821 | 2.825 | 4.422 | 835,592 |
| Compose native layers | 2.408 | 2.411 | 3.495 | 324,256 |
| Prepare and validate blocks | 0.611 | 0.611 | 0.943 | 44,128 |
| Plan dense covered prefixes | 0.048 | 0.049 | 0.156 | 9,640 |
| Deferred field observer | 0.011 | 0.011 | 0.018 | 24 |

The first observed frame had one 64-head aim batch. The renderer keeps every write to an aimed fixture in general arithmetic for that frame, including later color and white writes. Meanwhile the dense prefix plan covered all pixel rows in seven earlier color/white washes and one earlier white column. The renderer still validates their values. This mixed rig is already using the optimization kept from Afterglow #73. The old indexed coverage experiment in [Afterglow #151](https://github.com/tolgraven/afterglow/pull/151) stays archived, and [Afterglow #111](https://github.com/tolgraven/afterglow/pull/111) measures a different keyframe validator.

The public EDN has 101 completed renders, each joined to its original `:resolve-frame` stage on the same capture clock. The sink captured 239 of 240 expected slots and no incomplete universe set. 66 carried their current source and 173 held the previous source. Instrumentation adds overhead, and medians for nested spans need not describe the same frame. CPU and allocation apply to the producer thread. This run attributes the software stage on Linux.

From a checkout of the pinned Tolglow source, set `AFTERGLOW_ROOT` to the pinned Afterglow checkout and `archive` to the directory containing `profile.clj`. The benchmark classpath uses Leiningen 2.13.1.

```sh
cp=$(lein with-profile +benchmark classpath)
java -XX:ActiveProcessorCount=2 -Xms320m -Xmx640m -XX:TieredStopAtLevel=1 -XX:+UseG1GC \
  -Djava.awt.headless=true -cp "$cp" clojure.main "$archive/profile.clj" profile-replay.edn
```
