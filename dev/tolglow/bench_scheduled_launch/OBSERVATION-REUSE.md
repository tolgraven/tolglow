# Compact forecast reuse across owner commits

The probe used product revision `4f19a912c0651ba64723439237a155370f19607a`. Its source tree is identical to the later PR head `547f202befa6`. [PR #1226](https://github.com/tolgraven/tolglow/pull/1226) · [Measured receipt](observation-reuse-linux-x86_64.edn)

The first compact read after each observed owner commit recomputed the forecast even though the pending schedule contents and forecast wire rows stayed equal. The owner created a new pending-run vector on every tick. Across all 48 counted ticks, the registry, pages and fixture vector retained their identities. Compact reads of an already observed frame reused the forecast.

| Singleton fixture selectors | Forecast calls on 24 same-frame reads | Forecast calls on 24 first reads after commits | Fixture lookups on first reads after commits | Paired wall increase, p50 |
| ---: | ---: | ---: | ---: | ---: |
| 1 | 0 | 24 | 24 | 0.952 ms |
| 18 | 0 | 24 | 432 | 4.156 ms |

Same-frame reads invoked the singleton fixture resolver zero times in both workloads. For one singleton selector, median wall time for the whole compact observation was 12.218 ms on repeat reads and 13.919 ms after a commit. Median caller CPU time was 12.228 ms and 13.855 ms. For 18 singleton selectors, wall medians were 7.366 ms and 11.391 ms, and caller CPU medians were 7.318 ms and 11.367 ms. Compare paired reads within each workload. The workloads ran sequentially in a shared Linux JVM and their full-read tails varied.

The probe posts 18 agent cue launches across beats 200 and 201 with `schedule_events`. Both lines remain in the future. The rig has 2,048 pixels and 64 moving heads, with four base effects and no output sink. Every scheduled cue targets one registered head. In one run, one of the 18 cues selects a fixture by a singleton `:fixture-ids` vector and the rest use authored effect targets. In the other run, all 18 cues use singleton selectors.

Each pair calls `show/agent-observation` with `:profile :compact` twice. The first call reads the same committed frame as the preceding call. The owner then ticks forward 25 logical milliseconds and the second call reads its new committed frame. The harness checks that the frame incremented, the pending schedules are equal and the forecast wire rows are equal. Calls request compact snapshots without a wire-session base.

The count phase wraps the actual subscriber forecast and fixture resolver for 24 read pairs per workload, checks that their calls are outside the owner cycle, and delegates to the original code. The wrapper is removed before every owner tick. A separate timing phase uses 35 warm-up pairs and 100 measured pairs per workload with the production functions uninstrumented. The timings cover the whole compact observation on its caller thread and exclude the intervening owner tick. Forecast lookup counts identify the extra work, while the elapsed differences also include other observation changes between committed frames.

## Reproduce

From the evidence checkout, use the Leiningen classpath and paired Afterglow setup from the [calibration report](README.md). Set `product` to a checkout of PR revision `4f19a912c0651ba64723439237a155370f19607a` and put its sources first on the classpath.

```bash
java -Djava.awt.headless=true \
  -XX:ActiveProcessorCount=4 -XX:+UseG1GC -Xms768m -Xmx768m \
  -cp "$product/src:$product/src/shared:$classpath" clojure.main \
  -m tolglow.bench-scheduled-launch.observation-reuse \
  dev/tolglow/bench_scheduled_launch/linux-x86_64.edn \
  "$(git -C "$product" rev-parse HEAD)" /tmp/observation-reuse.edn
```
