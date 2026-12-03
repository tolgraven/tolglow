# Shared Linux beat-gate field capture

Tolglow `b3c6ef05b92ababf39c04562cabc1fb463695fb5` and Afterglow `a1f0a2951eb94ca6419162c439d09838dc0d5811` ran against 2,048 RGBW pixels. Debian OpenJDK 21.0.13 reported one JVM processor and 778,502,144 bytes of effective heap. The Xeon Platinum 8573C environment shared CPU with other development work. The Linux timings describe this diagnostic. [Pinned recipe](https://github.com/tolgraven/tolglow/tree/b3c6ef05b92ababf39c04562cabc1fb463695fb5/docs/performance/beat-gate-cost)

## Fixed step

Each of the eight arms captured 66 frames, 12 accepted command or rig receipts, and 1,092 ArtDMX packets. Within each workload, all four arms matched full models, ordered intents, receipts, and exact packets. The direct lane built 57 ordinary and seven cached numeric fields. Authored forecast built 15 ordinary and seven cached fields. Read the two ordinary/cached comparisons from the outside in.

| Lane | Arm | Field evaluator CPU total (ms) | Field evaluator allocation (bytes) | Owner tick wall p50/p95 (ms) | Owner tick CPU p50/p95 (ms) | Owner allocation p50 (bytes) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| Direct | Ordinary 1 | 22.44 | 3,338,304 | 4.09 / 9.14 | 3.06 / 6.76 | 643,296 |
| Direct | Cached 1 | 4.73 | 682,352 | 2.97 / 9.05 | 2.56 / 3.74 | 643,568 |
| Direct | Cached 2 | 5.70 | 682,296 | 2.83 / 11.44 | 2.34 / 3.68 | 643,464 |
| Direct | Ordinary 2 | 28.74 | 3,338,304 | 3.53 / 9.72 | 2.72 / 3.92 | 643,192 |
| Forecast | Ordinary 1 | 5.69 | 880,280 | 2.99 / 8.95 | 2.37 / 3.66 | 643,280 |
| Forecast | Cached 1 | 3.27 | 484,784 | 2.59 / 4.81 | 2.13 / 3.15 | 643,552 |
| Forecast | Cached 2 | 2.82 | 484,728 | 2.73 / 6.30 | 2.22 / 3.10 | 643,552 |
| Forecast | Ordinary 2 | 6.33 | 880,280 | 2.78 / 6.14 | 2.19 / 4.56 | 643,224 |

The field CPU and allocation fell in both mirrored pairs. Direct summed field allocation fell about 80%. Authored forecast fell about 45%. Raw reverse Link beat injection was refused by the original baseline. This script exercises a forward phase jump and epoch restart separately.

## Paced capture

Each arm warms for 160 nominal slots and measures the next 240. Counts include every in-memory handoff admitted by the publisher. The full receipt column includes warmup and drain. Every packet was compared with the ordinary typed renderer using each arm's observed source time and preceding source history.

| Lane | Arm | Render p50/p95 (ms) | Completed renders | Current / held | Measured sends | Full sends / packets | 6-second process CPU (ms) | Allocated bytes |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Direct | Ordinary 1 | 3.15 / 8.16 | 224 | 205 / 31 | 236 | 393 / 6,288 | 1,860 | 191,015,744 |
| Direct | Cached 1 | 2.67 / 9.17 | 218 | 202 / 33 | 235 | 393 / 6,288 | 1,340 | 175,456,032 |
| Direct | Cached 2 | 2.02 / 7.71 | 233 | 217 / 22 | 239 | 400 / 6,400 | 1,100 | 185,904,760 |
| Direct | Ordinary 2 | 2.69 / 7.35 | 229 | 217 / 18 | 235 | 397 / 6,352 | 1,370 | 194,902,168 |
| Forecast | Ordinary 1 | 3.85 / 11.55 | 232 | 213 / 26 | 239 | 394 / 6,304 | 1,870 | 223,520,200 |
| Forecast | Cached 1 | 4.44 / 23.97 | 181 | 153 / 55 | 208 | 353 / 5,648 | 1,490 | 179,819,224 |
| Forecast | Cached 2 | 5.10 / 27.70 | 191 | 175 / 51 | 226 | 385 / 6,160 | 1,190 | 188,870,176 |
| Forecast | Ordinary 2 | 4.26 / 24.73 | 206 | 196 / 42 | 238 | 395 / 6,320 | 1,350 | 202,960,888 |

The two paced workloads verified 3,110 transport receipts and 49,760 exact ArtDMX packets. The measured windows account for 1,856 of those receipts and 29,696 packets. Each row had fewer than 240 delivered slots, and each delivery was classified as current or held. The direct cached arms lowered median render time but had higher p95 and the same or fewer current sends in both mirrored pairs. The forecast cached arms took longer to render and delivered fewer current frames in both comparisons. Their lower process CPU and allocation occurred during fewer completed renders. This diagnostic establishes the stage savings and byte parity. Whole-show benefit remains unproven on a quiet host.

## Receipts

[Fixed](matched-fixed.edn) · [Paced direct](matched-paced-direct.edn) · [Paced forecast](matched-paced-forecast.edn) · [SHA-256](SHA256SUMS)
