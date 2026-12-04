# Scheduled rich colour output

This replay launches the stock wash and 60%-opacity keyhole over 192 RGB fixtures and one white-only head. It uses `show/start!`, two effect workers, the regular 40 Hz producer and independent publisher, and the normal adaptive-keyframe defaults. The sink encodes ArtDMX into memory. It has no physical or network destination.

Run the script from the Tolglow checkout containing the 193-fixture host acceptance test. Point `AFTERGLOW_ROOT` at the paired checkout. The script uses the test only to build its initial show model. All measured frames run through the scheduled production host. Pass the destination EDN path, number of warmup slots, and number of measured slots. For example, with the script at an absolute path in `PACED_SCRIPT`:

```sh
export TOLGLOW_REV="$(git rev-parse HEAD)"
export AFTERGLOW_REV="$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)"
lein with-profile +test run -m clojure.main "$PACED_SCRIPT" /tmp/rich-paced.edn 100 240
```

The four sequential arms are general, typed, typed, general. Each runs in a new host within the same JVM. The script verifies the final composition route before shutdown, complete coverage of the three expected universes and the unchanged white-channel byte on every active delivery. It observes show faults during playback. After the observation window it fences publication, lets the scheduler finish, then matches stored receipts to the corresponding in-memory send.

`sent` counts slots with a delivery. `sent-with-current-source` counts deliveries generated for that slot's timestamp and received before the next slot. A delivery counted as `held` reused the previous source. `complete-within-25-ms` counts completed renders whose measured cost fit one period. These counts can differ. Use the separate fixed-step paired capture for same-time output comparisons.

The Linux run uses OpenJDK 21, two JVM-visible processors, a 1,100 MB maximum heap and first-tier compilation. Retain CPU configuration, Java version and host identity alongside an independent Mac run.

### Captured Linux run

| Arm in execution order | Current output | Held | Skipped | Render cost p95 |
| --- | ---: | ---: | ---: | ---: |
| General | 54 | 183 | 3 | 75.15 ms |
| Typed | 192 | 48 | 0 | 26.97 ms |
| Typed | 197 | 43 | 0 | 28.00 ms |
| General | 66 | 173 | 1 | 55.78 ms |

Each arm measured 240 slots after 100 warmup slots. Typed composition delivered a fresh source on 389/480 slots and sent an earlier frame on 91. The general compositor delivered a fresh source on 120/480 slots, held 356 and skipped four. The publisher delivered all 480 scheduled typed slots to the sink, with observed maximum send gaps of 41.75 and 40.37 ms. This run used a shared Linux machine and one JVM. GC, OS scheduling and other activity can affect individual misses and the difference in timing between the two general arms. A separate same-time oracle checks channel and fixture values.

An earlier diagnostic checked for faults after closing the scheduler, which interrupts in-flight work. That diagnostic failed without saving enough detail to identify the fault. The recorded run observed errors during playback and sampled the final route before shutdown. It observed zero show or instance errors during playback.
