### Paired target-picker allocation replay

The quiet Naut result of 9.502 ms p50 used `b6e47f28365` with Afterglow `b80b3452`, with sampled load 3.19–3.93. The later 9.472 ms arm used `6937b655a93` with Afterglow `8c4cb064`, with sampled load 3.78–4.10. Current #938 head `4416ca0063` has the same source tree as that later Tolglow arm. #1020 separately qualified its supplied-ID change on the later pair and is present in the current master. [Quiet run](https://github.com/tolgraven/tolglow/issues/918#issuecomment-7363893007) · [Later Naut arms](https://github.com/tolgraven/tolglow/issues/918#issuecomment-7365292390) · [Supplied-ID change](https://github.com/tolgraven/tolglow/pull/1020)

I tested a local change to `targets/remember` that updates the category maps directly and reuses a single increment function. It retains the picker’s fixture, group, volume, cue and effect counts, including restored map values and counts for repeated fixture IDs. The comparison used Linux OpenJDK 21, one effective JVM processor and a 2 GiB maximum heap, with Tolglow master `808c904d9c`, #938 `4416ca0063` and Afterglow `8c4cb064`. The local combined tree `bda8a5eb7f` resolved only the test namespace registration conflict. The production variant changes one file.

The 1,152 compatibility cells matched serialized usage and complete results. The 120 alternating admission pairs replayed three committed, fully prepared 64-launch snapshots. Every arm installed 64 preparations and returned the same complete owner model and ordered receipts. Allocation p50 moved from 2,790.1 to 2,688.8 KiB. The paired median dropped **101.5 KiB** and every pair saved at least 100.4 KiB. Paired CPU change was −0.156 ms at p50 and +2.835 ms at p95.

On an actual warmed owner, the same mixed rig had 2,112 fixtures, 100 standing instances and four measured 64-launch bursts per arm in baseline / candidate / candidate / baseline order. The diagnostic kept 25 ms logical ticks and gave background publication 120 ms before the next owner drive. It used the capture sink for every packet.

| Prepared stack | Baseline A1 | Candidate B1 | Candidate B2 | Baseline A2 |
| --- | ---: | ---: | ---: | ---: |
| Whole owner wall p50 / p95, ms | 122.42 / 180.04 | 82.47 / 207.82 | 141.00 / 321.49 | 109.87 / 215.81 |
| Whole owner CPU p50 / p95, ms | 36.58 / 42.95 | 34.43 / 68.67 | 39.64 / 57.75 | 37.73 / 71.01 |
| Whole owner allocation p50 / p95, KiB | 9,554.7 / 11,319.2 | 9,465.8 / 20,547.9 | 9,497.7 / 11,199.3 | 9,642.4 / 9,689.6 |
| Owner compiles on measured beats | 2 | 13 | 2 | 0 |

All 16 bursts rendered on their scheduled beat. All 1,280 preparations, including warmup, were installed. One-minute load was 9.0–12.3 at prepared-stack arm boundaries.

Across the prepared stack’s 12 capture combinations, every one of the 100 ordered ArtDMX frame digests matched. The comparison included stock and candidate, explicit targets and fixture-ID selectors, and inline, prepared-ahead and threaded operation. Each prepared capture installed all 128 launches. Aggregate digest `8bb30ba2bc66fe7ca5cc0dd8160df62473281202e2214d20b5fac46edb96ebd1`.

| Exact master | Baseline A1 | Candidate B1 | Candidate B2 | Baseline A2 |
| --- | ---: | ---: | ---: | ---: |
| Whole owner wall p50 / p95, ms | 234.89 / 376.28 | 96.97 / 571.70 | 151.50 / 504.84 | 107.18 / 369.61 |
| Whole owner CPU p50 / p95, ms | 53.83 / 95.01 | 41.21 / 62.84 | 41.68 / 92.67 | 34.44 / 67.42 |
| Whole owner allocation p50 / p95, KiB | 10,042.0 / 26,285.7 | 9,918.2 / 15,891.5 | 9,983.0 / 10,791.7 | 10,082.0 / 11,795.5 |
| Owner compiles on measured beats | 23 | 10 | 1 | 2 |

All 16 exact-master bursts also rendered on their scheduled beat. The four exact-master captures matched the same full 100-frame digest sequence, across baseline and candidate and both target forms. One-minute load was 15.2–18.6 at exact-master arm boundaries. The whole-frame allocation median fell in both adjacent comparisons on each source pair. Wall time moved in opposite directions between the adjacent comparisons, with uneven frame compiles and host load. The quiet-Mac target remains open.
