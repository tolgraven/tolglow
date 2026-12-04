# Late source renders in the scheduled Showcase

This offline join reads the existing [showcase-c1.edn.gz](https://github.com/tolgraven/tolglow/blob/b175484390af4cad706d82396d30dcf32eca44ac/showcase-c1.edn.gz) with SHA-256 `d597a52aea9caaed0fbea4000b4e34c12d9271241111d703984497bc3d4b7fd2`. That capture used Tolglow `906e5eb0b26084516f75ec7b78ebbac9513901fe` and Afterglow `6545eb4569af7c72910a4476627d8614b8c4ba4b`. It ran the scheduled 40 Hz, 129-fixture Showcase on shared Linux with two effect workers, Java 21.0.13 with C1-only compilation, direct presentation, and in-memory ArtDMX. The analysis starts no show or device.

There were 202 ready source renders in slots 1–920. The 83 with `:ready-at-ms > :deadline-ms` each join to six producer spans by `:slot`. In 80 of the 83, observed start-to-ready duration also exceeded the scheduled lead. The remaining three fit the booked lead and missed after the producer's late wake reduced the available interval. None of the 83 late source renders was current at its own target. Of all 202 complete renders, 131 took more than 25 ms and 119 met their own scheduled deadline.

| Largest exclusive wall interval | Late renders |
| --- | ---: |
| Effect engine | 47 |
| Fixture-output resolution | 15 |
| Other work inside render-frame | 14 |
| Other producer work | 4 |
| Publisher completion handoff | 2 |
| Spatial advance | 1 |

The join clips every wall-time span to this render's observed start and ready time. It subtracts the engine, spatial and resolution children from the enclosing render-frame span. It subtracts render-frame and completion wall time from the producer interval to get the outer remainder. CPU values are complete calling-thread spans. Engine calling-thread CPU excludes time consumed by the effect workers.

| Slot | Wall time after the deadline | Largest recorded interval |
| ---: | ---: | --- |
| 677 | 428.56 ms | 371.52 ms in the rest of render-frame, around the three named sub-stages |
| 623 | 336.81 ms | 348.83 ms wall in fixture-output resolution with 2.70 ms owner CPU |
| 532 | 302.48 ms | 242.98 ms outside render-frame and completion |
| 605 | 280.88 ms | 122.61 ms wall within the engine with 1.44 ms owner CPU, alongside 113.38 ms wall in spatial advance with 0.35 ms owner CPU |

At the first Tube sparkle source, slot 231 was 148.51 ms late and spent 88.81 ms in the engine with 0.86 ms owner CPU. The first Beam shafts, Aim LFO and Bloom halo source at slot 381 was 220.18 ms late. Its engine span was 62.31 ms wall and 0.97 ms owner CPU, with another 84.63 ms inside the uninstrumented part of render-frame and 85.12 ms in the outer producer remainder.

These spans locate elapsed time. The scheduled capture has no inline compilation stage, completion-queue trace, or aligned GC intervals, so it cannot assign those mechanisms to its late slots. The [separate synchronous replay](https://github.com/tolgraven/tolglow/tree/ad2bad7bd9a42af0a901b96f1d466dbac728e90f) does identify launch compilation, two effect completion-queue waits and two overlapping GC pauses at specific logical ticks. Its digests apply to fixed-time, synchronous encoding. The scheduled capture has a separate output clock and source admission. The [merged profiling change](https://github.com/tolgraven/tolglow/pull/1179) improves effect outcome labels and shares none of these timing scopes.

To reproduce, run `clojure.main join.clj showcase-c1.edn.gz` with Clojure 1.12.7 on the Java classpath. The program prints the rollup, the two launch rows, the eight worst deadline misses, and the five longest on-time renders. [Full offline output](report.edn)
