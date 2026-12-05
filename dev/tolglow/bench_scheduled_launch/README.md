# Scheduled agent launch cost on Linux

[Issue #830](https://github.com/tolgraven/tolglow/issues/830) · [EDN receipt](linux-x86_64.edn)

The Linux run measured **675.6 µs per launch** for a cached single-target cue. On separately timed validation lines, the estimate exceeded the observed median by 0.960 ms for five cues and 2.389 ms for thirteen cues.

| Example due beat | Launches | Estimated extra tick | Observed extra tick, paired p50 | Observed extra tick, paired p95 | Full launch tick p99 |
| ---: | ---: | ---: | ---: | ---: | ---: |
| 1125 | 5 | 3.378 ms | 2.418 ms | 8.966 ms | 29.191 ms |
| 1126 | 13 | 8.783 ms | 6.394 ms | 20.785 ms | 32.549 ms |

![Paired Linux timings by cue count. The five-launch and thirteen-launch estimates sit above their observed medians.](linux-x86_64.png)

The no-launch control had 200 matched pairs with a paired median of −0.099 ms and a p95 of 19.183 ms. The 4- and 24-launch calibration medians were 3.031 and 14.241 ms, or 757.8 and 593.4 µs per launch. The validation medians for extra owner-thread CPU time were 2.116 and 6.037 ms. All 1,200 timed ticks compiled zero programs. The validation phase used 100 rounds, with one sample for each launch count per round. Two of the five-launch ticks and eight of the thirteen-launch ticks exceeded 25 ms.

The run used Linux 6.18.64 on an Intel Xeon Platinum 8573C with a four-CPU cgroup quota, OpenJDK 21.0.13, G1 and a 768 MiB heap. System load average rose from 2.75 to 3.50 during sampling. The EDN receipt contains the full timing distributions, JVM options, GC counters and individual samples.

## What the benchmark measures

Both manually ticked runtimes use the grid layout from `tolglow.bench-show/corpus`, with 2,048 pixels, 64 moving heads and four running effects. Each head has a registered cue whose effect has one exact target and a dimmer expression. One runtime posts both beat lines through the public `schedule_events` agent adapter. The other follows the same logical time and tick sequence with an empty schedule. Trials alternate which runtime's due tick is timed first. The owner step immediately preceding each timed tick is 25 logical milliseconds earlier. The harness advances the logical clock manually.

The benchmark verifies each accepted event ID and due beat, every fired event and its rendered target, and the expected increase in that head's captured DMX byte. The sink holds DMX bytes in memory. The two lines contain disjoint sets of cues whose half-beat lifetime avoids overlap. The first line's paired delta includes checking the later pending line.

The measurement is the wall time of `show/tick!` with the scheduled launches, minus the matched tick with an empty schedule. It includes due-event delivery, first-frame instance evaluation, rendering and the in-memory handoff. The receipt includes owner-thread CPU time as a cross-check and retains all samples, including outliers. CPU time excludes time on the effect workers. A separate series with an empty schedule on both runtimes measures pairing noise.

Training divides each paired wall delta by its launch count, takes the median for each trained count (4 and 24), then averages those two medians. The resulting coefficient is fixed before the separately timed 5-launch and 13-launch validation lines. Their estimate is the coefficient multiplied by the count. All target programs were cache-warmed before sampling, and the harness fails if the owner compiles any program on a sampled tick.

The estimate covers this workload's incremental owner work on the due tick. It excludes schedule posting, uncached compilation, GPU work, steady-state effect cost, Room rendering, physical output and model inference. A shared Linux runner's wall-time tails include JVM and system noise. The Linux timings apply to manual owner ticks. Scheduled frame deadlines, macOS timing and venue qualification remain unverified.

## Reproduce

Use [Tolglow 7cb2abe023b6](https://github.com/tolgraven/tolglow/commit/7cb2abe023b617bea2d0c1824f5d72e562a2dfd4) with this evidence branch's benchmark and [Afterglow 66dde0b4e195](https://github.com/tolgraven/afterglow/commit/66dde0b4e195f4138329d03d5c455d1dffe2c59f), the paired revision pinned by Tolglow's CI at that commit. From this branch's root, set `AFTERGLOW_ROOT` to the paired checkout and run with Leiningen and JDK 21.

```bash
classpath=$(lein with-profile +benchmark classpath)
java -Djava.awt.headless=true \
  -Dtolglow.benchmark.base=7cb2abe023b617bea2d0c1824f5d72e562a2dfd4 \
  -Dtolglow.benchmark.afterglow="$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)" \
  -XX:ActiveProcessorCount=4 -XX:+UseG1GC -Xms768m -Xmx768m \
  -cp "$classpath" clojure.main -m tolglow.bench-scheduled-launch \
  80 100 /tmp/scheduled-launch-cost.edn
```

The final arguments select warm-up rounds, rounds per measured phase and the output file. A round has two beats. The receipt records the machine, runtime arguments, system load and garbage collection counters, and provides the measured `:unit-cost` map usable by the launch forecast.

## Production forecast check

The [API receipt](forecast-query-linux-x86_64.edn) applies the measured calibration to `show/launch-forecast` at product revision `cf51d0e3c05e72141930c83c80c3e084eae20600`. The production function returned 3.378 ms for five launches due at beat 1125 and 8.783 ms for thirteen launches due at beat 1126. Moving a cue from beat 1125 to 1127 and cancelling a cue at beat 1126 yielded counts of four, twelve and one on beats 1125, 1126 and 1127. Repeated reads preserved the committed state, schedule and captured bytes.

With 18 launches pending, 300 timed reads after 100 warm-up calls took 0.942 ms p50, 1.512 ms p95 and 2.587 ms p99 wall time. The caller used 0.948 ms p50, 1.506 ms p95 and 2.103 ms p99 CPU time. These calls ran between owner ticks and their timings are excluded from the per-launch calibration.

From the evidence checkout, reuse the classpath above and set `product` to a checkout of that production revision. Add its sources first on the classpath.

```bash
java -Djava.awt.headless=true \
  -XX:ActiveProcessorCount=4 -XX:+UseG1GC -Xms768m -Xmx768m \
  -cp "$product/src:$product/src/shared:$classpath" clojure.main \
  -m tolglow.bench-scheduled-launch.check-forecast \
  dev/tolglow/bench_scheduled_launch/linux-x86_64.edn \
  "$(git -C "$product" rev-parse HEAD)" /tmp/scheduled-launch-forecast-query.edn
```
