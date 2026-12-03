# Where the weighted-live slots went

Offline audit of the four saved **3 December 2026** Linux captures from Tolglow `53cedcb97cd3788ac2a018206875a45f604e67ac` and Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. Each tested 2,048 RGBW pixels, 64 moving heads and 18 in-memory ArtDMX universes with Java 21.0.13 C1, two effect workers and a 25 ms slot grid. The measured window is slots 161–400. The input digests in `capture-timestamps.json` match the published raw-capture hashes. The audit used saved files. [Original captures, clocks and environment](https://github.com/tolgraven/tolglow/tree/d2cb16c482e002fde9181e8367075562274411e4)

| Arm | Current | Held, late producer | Held, prior attempt still open | Held, lead reserved | No publisher row | Measured pre-send expiry |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Default | 72 | 35 | 2 | 131 | 0 | 0 |
| Producer stages | 76 | 33 | 2 | 128 | 1 | 0 |
| Stage repeat | 50 | 42 | 13 | 135 | 0 | 0 |
| Producer stages + JFR | 58 | 45 | 5 | 132 | 0 | 0 |

All on-deadline producer results reached the sink as current in all four arms. No late producer's source appeared in the saved sink receipts or tail. The first stage arm's late producer for slot 321 is in the no-publisher-row column. No measured missed producer wake was recorded in these four arms. `slots.csv` records every nominal slot and the observed source slot, both actor timestamps, the previous/next producer targets when available, and detailed stage data.

The next-render planner takes the previous attempt's finish timestamp and the next ticket's reserved lead. It selects the first grid deadline at or after their sum, with a floor of the slot after the previous target. Replaying this expression matched every pair of observed neighboring producer attempts that bracketed producer gaps in the four measured windows. In the JFR arm, 115 of the 132 skipped targets after the prior attempt finished already had their next scheduled render running when the skipped deadline passed. The five earlier overruns still lacked producer readiness for the prior attempt at the skipped deadline. These comparisons identify how the saved schedule arose. A different lead changes when the producer starts and may change subsequent completions. [Producer ticket and lead](https://github.com/tolgraven/afterglow/blob/b191f62a1a4f48bf97af9c85d461fa2254aa32e6/src/afterglow/output/timeline.clj#L21-L44) · [Ready timestamp and deadline check](https://github.com/tolgraven/afterglow/blob/b191f62a1a4f48bf97af9c85d461fa2254aa32e6/src/afterglow/output/scheduler.clj#L96-L125)

## JFR arm at individual slots

| Target slot | Producer evidence | Publisher evidence |
| ---: | --- | --- |
| 162 | Slot 161 finished at 4936.973 ms. Adding the next ticket's 48.018 ms lead gives 4984.991 ms, beyond slot 162's 4971.493 ms target. Slot 163 started at 4948.836 ms. | Held source 161. Sink at target +2.497 ms. |
| 187 | Ready +31.925 ms. Resolve wall / producer CPU 32.716 / 32.414 ms. Engine 5.584 / 2.185 ms. The effect named `:spatial` had zero evaluator calls and an interpolated keyframe. The JFR interval had zero possible pause overlap. | Held source 182 at +1.226 ms. Source 187 never appeared through the saved tail. |
| 188 | Slot 187 was still rendering when this target passed. It became ready at 5628.417 ms and finished at 5637.633 ms, after the 5621.493 ms target. | Held source 182 at +1.285 ms. |
| 191 | Ready 0.390 ms early despite 55.893 ms start to ready. It had two endpoint evaluator calls for `:spatial`. | Current at +8.163 ms. Within that interval, 7.949 ms ran from publisher start to the pre-call send timestamp. |
| 195–196 | 195 had no producer ticket under the recorded lead. 196 became ready 13.852 ms after target. | 195 reached the sink at +17.372 ms, the largest measured target-to-sink value. Its 9.093 ms delay before publisher start was beyond the known spacing guard. On 196, the previous callback return plus the 12.5 ms guard accounts for the first 5.192 ms of the 8.105 ms start delay. |
| 257 | Largest readiness miss at +37.838 ms. Spatial 36.571 ms elapsed, resolve 20.320 ms, engine 10.389 ms. The `:spatial` effect interpolated with zero calls; the JFR interval had zero possible pause overlap. | Held source 253 at +6.000 ms. The spacing guard accounts for 4.199 ms of the 4.348 ms publisher start delay. |
| 278 | Ready +35.501 ms. The `:spatial` effect took two endpoint samples. Spatial elapsed was 48.538 ms and the engine was 12.709 ms. The JFR interval had zero possible pause overlap. | Held source 276 at +1.534 ms. |
| 297 | The next producer targeted 298 under the recorded lead. | Held source 290. Publisher start to pre-call timestamp was 12.634 ms, this arm's maximum. Driver entry to encoded sink receipt took 0.306 ms. |
| 317 | Ready 2.319 ms early. | Current at +6.495 ms. Its 4.164 ms driver-to-sink interval was the arm's maximum. |

All 58 current sources in this arm took more than 25 ms to render. Each still met its own ready deadline thanks to its assigned start. Among all 45 late completions, the spatial field stage was the largest of the four timed child operations in 39 and resolve was largest in six. The effect named `:spatial` took two endpoint calls on 20 of the 45 late completions and 10 of the 58 on-time completions. It interpolated with zero evaluator calls on the others. Those are effect outcomes. The `:spatial` stage measures the separate field sampling call, and `:engine` covers coordinator, worker and keyframe work together. The saved effect rows count worker callbacks. The exact keyframe admission interval and its share of engine elapsed were unmeasured. [Effect sample definitions](https://github.com/tolgraven/tolglow/blob/53cedcb97cd3788ac2a018206875a45f604e67ac/dev/tolglow/perf/effect_samples.clj#L4-L38) · [Where the worker evaluates keyframes](https://github.com/tolgraven/afterglow/blob/b191f62a1a4f48bf97af9c85d461fa2254aa32e6/src/afterglow/runtime/engine.clj#L337-L355)

## Publisher timestamp definitions

| Interval in the JFR arm | p50 ms | p95 ms | Max ms |
| --- | ---: | ---: | ---: |
| Target to publisher start after the lock and slot selection | 0.124 | 0.683 | 9.093 |
| Publisher start to pre-call send timestamp | 1.300 | 3.082 | 12.634 |
| Pre-call timestamp to capture driver entry | 0.010 | 0.035 | 0.172 |
| Capture driver entry to encoded ArtDMX receipt | 0.054 | 0.120 | 4.164 |
| Encoded receipt to callback return | 0.234 | 0.466 | 4.712 |
| Callback return to publisher timing-row finish | 0.021 | 0.068 | 2.222 |

The publisher's start already comes after lock acquisition. Before the `sent-at-ms` stamp it admits queued results, selects a source, materializes output buffers, applies final output preparation and can capture a wire snapshot. The driver receipt separately brackets creation of the in-memory ArtDMX datagrams. Everything here is elapsed time. Preemption can occur inside any interval. The known spacing guard is a lower bound on when the next successful publisher attempt may start. The remaining target-to-start time does not distinguish timer wake, runnable time or lock contention. [Publisher implementation](https://github.com/tolgraven/afterglow/blob/b191f62a1a4f48bf97af9c85d461fa2254aa32e6/src/afterglow/output/scheduler.clj#L276-L299) · [Expiry and handoff stamps](https://github.com/tolgraven/afterglow/blob/b191f62a1a4f48bf97af9c85d461fa2254aa32e6/src/afterglow/output/scheduler.clj#L164-L193) · [Publisher timing and spacing](https://github.com/tolgraven/afterglow/blob/b191f62a1a4f48bf97af9c85d461fa2254aa32e6/src/afterglow/output/scheduler.clj#L320-L364) · [In-memory driver](https://github.com/tolgraven/tolglow/blob/53cedcb97cd3788ac2a018206875a45f604e67ac/dev/tolglow/perf/weighted_live/transport.clj#L52-L66)

A real post-prepare expiry occurred during **cold slot 1** in the JFR arm. Its publisher started at 965.551 ms with an expiry boundary of 971.493 ms. The timing row finished at 980.982 ms with `expired-before-send? true` and no sink callback. The precise check time and selected source were absent from that row. Slot 2 had no publisher attempt. Slot 3 sent idle output. The default arm also recorded a cold slot 1 expiry. The one measured publisher omission was a different case in the first stage arm. As the earlier report documented, slot 320's successful callback returned after slot 321's deadline, so the next attempted publisher slot was 322. This audit additionally brackets 21.150 ms of slot 320 between publisher start and its send timestamp and shows that the separate slot 321 producer also missed readiness by 41.639 ms. [Previously reported skipped slot](https://github.com/tolgraven/tolglow/tree/d2cb16c482e002fde9181e8367075562274411e4#capture-results)

## Unresolved measurements, in order of impact in this arm

1. The producer's spatial and resolver tails matter most for fresh slots here. Preserve per-ticket lead history and measure the spatial and resolver subspans on adjacent ready and late producer tickets. Distinguish endpoint evaluation and keyframe admission/validation from worker dispatch, waiting and producer CPU. The existing engine span is too broad to assign its elapsed time to one of those activities.
2. Publisher admission, buffer materialization and output preparation share one broad interval. Separate those work spans and the deadline check. A timer-requested wake plus a lock-entry stamp would also distinguish the unassigned part of slot 195's 9.093 ms delay, and slot 196 has a measured spacing component.
3. A pre-send expiry record can retain the attempted source, last preparation/check timestamp and safety fallback outcome. The cold slot 1 records locate the failed gate but lack those details. The warm captures contain no pre-send expiry to attribute in this arm.

These are gaps in the existing receipts. The audit launched no benchmark, and the Naut gates and queue are separate.

## Reproduce offline

`capture-timestamps.json` is a projection from the four original CLI EDNs. It retains surrounding tickets and publisher attempts, including warmup and drain, so first/last measured gaps can be checked. Using Python 3.10+ and the projection needs only the standard library. To extract a projection from the original EDNs, install `edn-format` and use `--edn-directory` with the four original filenames. The `original-sha256` fields identify those inputs. `slots.csv` and `summary.json` are derived from the same script.

```sh
mkdir -p audit-replay
python3 audit.py --projection capture-timestamps.json --output audit-replay
cmp slots.csv audit-replay/slots.csv
cmp summary.json audit-replay/summary.json
```
