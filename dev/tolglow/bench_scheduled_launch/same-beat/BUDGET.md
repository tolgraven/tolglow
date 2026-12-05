# Same-beat agent launch limit

[Issue #830](https://github.com/tolgraven/tolglow/issues/830) · [Previous rehearsal](README.md) · [Qualification harness](qualify.clj) · [Functional receipt](budget-functional.edn) · [Checksums](BUDGET-SHA256SUMS)

The capture uses the same 2,048 RGBW pixels, 64 moving heads, four active effects, and 120 BPM as the previous rehearsal. The agent requests one exact-target cue per mover on beat 4.0. The operator schedules a cue on its own RGBW pixel for that beat.

## Captured show output

The capped arm admits the first eight agent events and returns 56 individual `:over-budget` refusals. All eight fire at beat 4.0. Every mover's due-frame dimmer byte matches its reference. The admitted movers match the uncapped output, and the remaining movers match the operator-only capture. The operator's separate pixel reaches `[87 10 39 58]` in both arms, matching the operator-only control. The three 18-packet ArtDMX capture hashes match an uncapped show that receives only the kept eight launches. The uncapped 64-launch and operator-only hashes reproduce the published rehearsal.

Across two posts, the first five and then the first three of the next 59 are admitted. The second post returns the other 56 refusals. An operator's attempt to move a separate agent event from beat 6.0 into the full line receives `:over-budget`. It stays pending at beat 6.0 and fires there. The disallowed events from the beat-4 posts do not remain queued. The post receipts retain all 56 decisions even when the shared recent list rolls over.

The final product commit `3a31bffa0e8c7ff93fbcb716c115a8b5a387adba` repeated the capture after the Studio operator control and dense-clock correction landed on the branch. All 16 sampled frames across the five arms matched the earlier `504f987c` run. The paced distributions below were measured on `504f987c`. [Final capture](budget-functional-final.edn) · [Comparison script](verify-final-functional.clj)

## Paced owner ticks

**The capped arm reached 34.73 ms at p99, so the 25 ms wall-time acceptance remains open.** It exceeded 25 ms on two of 120 due ticks. The arm with the cap disabled exceeded 25 ms on 14 of 120. Both arms compiled zero programs on the due tick. [Tolglow revision used for both arms](https://github.com/tolgraven/tolglow/commit/504f987c299422b8c818c5fee5d71efa1bbd5d1b)

| Run | Launches on the beat | Forecast incremental agent work | Due wall p50 | Due wall p95 | Due wall p99 | Due wall over 25 ms |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| [Cap of eight](budget-paced-capped.edn) | 8 | 5.405 ms | 8.11 ms | 16.53 ms | 34.73 ms | 2 / 120 |
| [Cap disabled](budget-paced-unlimited.edn) | 64 | 43.239 ms | 16.79 ms | 38.12 ms | 115.00 ms | 14 / 120 |

![Owner tick wall time with the eight-launch cap and with the cap disabled. Both p99s are above the 25 ms line.](budget-timings-linux-x86_64.png)

Owner-thread CPU at p99 was 17.62 ms with the cap and 94.11 ms with it disabled. The two capped outliers occurred at beats 43 and 55. Their wall times were 34.73 ms and 60.07 ms, with 29.10 ms and 14.58 ms of owner-thread CPU respectively. The 64-event post took 19.78 ms at p50 and 99.54 ms at p99 with the cap, and 21.30 ms at p50 and 51.75 ms at p99 with it disabled. In each arm, 33 of the 120 post calls took longer than 25 ms.

The capped and uncapped arms ran in that order in one JVM. They used OpenJDK 21.0.13 on Linux 6.18.64, Intel Xeon Platinum 8573C, CPUs 0–3, a four-CPU cgroup quota, two effect workers, one spatial worker and a 768 MiB heap. The one-minute load average fell from 8.39 to 4.11 during the capped run and from 4.50 to 1.79 during the uncapped run. The arms experienced different load.

An earlier pre-cap run used the same fixture and had a one-minute load average of 10.36 to 9.35. Its 64-launch due ticks measured 84.94 ms at p50 and 459.30 ms at p99, with 116 of 120 above 25 ms. The capture leaves this run available as a reference for the more heavily loaded host. [Pre-cap receipt](budget-paced-before.edn)

Each timed arm uses 120 due ticks, one burst per beat, after priming all 64 target programs and warming the show. A monotonic wall clock paces the real owner at 40 Hz with exactly 25 logical milliseconds between ticks. An overrun can rebase the following wall deadline while preserving every logical tick. The receipt tracks rebases, wake lag, the measured wall time of the due call to `show/tick!`, and owner-thread CPU time. Percentiles are nearest rank. Owner-thread CPU excludes worker CPU. The tick's wall time includes scheduled delivery, effect evaluation, CPU rendering, and the in-memory DMX handoff. A separate caller measurement surrounds each public agent post, including its validation and owner cycle. The functional move refusal took 19.06 ms including its owner cycle in one observation.

The forecast uses the published coefficient of 675.615375 µs per cached launch. It estimates incremental agent work for the committed beat line. The measured owner tick also includes the base show and operator cue. The explicit launch count limit is the only agent admission budget applied by this test. [Calibration receipt](https://github.com/tolgraven/tolglow/blob/e567ca721c61d83f7e65ec3f26f7a68ea5d20443/dev/tolglow/bench_scheduled_launch/linux-x86_64.edn)

The receipt records CPU affinity, cgroup quota and usage, Linux load average, OpenJDK arguments and garbage collection counters. The harness excludes the independent output scheduler, physical output and fixtures, Room rendering, GPU evaluation, uncached compilation, and model inference. These runs measure the owner tick on this workload. The wall measurement includes preemption on the shared test host.

## Reproduce

Use the evidence checkout for its benchmark classpath and the paired Afterglow revision `66dde0b4e195f4138329d03d5c455d1dffe2c59f`. Set `product` to the Tolglow revision under test. The receipt records both source revisions. Run in a Linux shell with OpenJDK 21, changing the `taskset` CPU list to match the available CPUs.

```bash
export AFTERGLOW_ROOT=/path/to/afterglow
product=/path/to/tolglow-product
artifacts=dev/tolglow/bench_scheduled_launch/same-beat
classpath=$(lein with-profile +benchmark classpath)
run_rehearsal() {
  taskset -c 0-3 java -Djava.awt.headless=true \
    -XX:ActiveProcessorCount=4 -XX:+UseG1GC -Xms768m -Xmx768m \
    -Dtolglow.rehearsal.product="$(git -C "$product" rev-parse HEAD)" \
    -Dtolglow.rehearsal.afterglow="$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)" \
    -cp "$product/src:$product/src/shared:$product/resources:$classpath" \
    clojure.main "$artifacts/qualify.clj" "$@"
}
out=$(mktemp -d)
run_rehearsal suite "$artifacts/master.edn" 120 "$out"

# Replay the earlier pre-cap run with its recorded source revision.
product=/path/to/tolglow-pre-cap
run_rehearsal paced :unlimited 120 "$out/budget-paced-before.edn"
```

The suite writes a functional receipt followed by the capped and uncapped timing receipts. It runs each arm on a fresh owner in the same JVM.
