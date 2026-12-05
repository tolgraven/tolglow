# Reusing projections while fitting tick observations

The layout-reuse experiment preserved the exact published a58 wire across 36 candidate envelopes, including snapshots, deltas and pages. Its 25 reprojected a58 snapshots also matched the published bytes. All 61 envelopes passed schema validation, and the pinned Qwen tokenizers reported identical counts. The five-hold and 320-hold deltas reconstructed their fresh snapshots, and their retained-basis pages recovered the omitted rows.

## Observer CPU time

The single JDK 21 Tier 1 process read the same committed states in candidate → a58 → a58 → candidate order. Each round used 10 warmup reads and 20 measured reads per workload. The table shows the median thread CPU time in each of the two rounds for each source. The full samples summary includes p95 and wall time.

| Local read | a58 first / second, ms | Reuse first / second, ms |
| --- | ---: | ---: |
| 2023 red show snapshot | 2.91 / 2.47 | 2.28 / 2.61 |
| Five-hold snapshot | 12.78 / 9.02 | 5.03 / 9.17 |
| Five-hold delta | 12.80 / 8.07 | 5.29 / 8.03 |
| 320-hold snapshot | 453.41 / 414.89 | 139.98 / 141.71 |
| 320-hold delta | 445.58 / 342.13 | 138.02 / 146.52 |

The dense improvement is present in both rounds. The 2023 snapshot and five-hold delta have smaller differences relative to their round-to-round variation. For a repeat, pin the same quiet Linux host, keep the same committed fixture inputs, and run independent JVMs under the intended production JIT settings. Alternate launch order and use more warmup reads and repeated timing rounds for the small workloads. The measured scope is the local observation read path. [Raw CPU and wall summaries](worker-timing.json)

## Source pins

- Reuse code commit `98f13bd13325d82053468baaadd9cc98ee0221ac`, observation source blob `d01992ad22d341800e85356f0006fae30de5bb3e`.
- Published comparison commit `a58c224638d5457fa17b20cfdb0179bdc9d5de98`, observation source blob `b76a8a9c169e7ace52c0a1c4ce11b331825f480d`.
- The qualification used the same Afterglow, schema and model-tokenizer pins as the primary capture. [Primary evidence and reproduction](../README.md)
- The uncompressed reuse trace SHA-256 is `b6a9f1377e9c041998b67596d4b696643ab200fa5ae5e30fb2dd59e8e31b7115`. [Complete source and measurement pins](source-pins.json)

To repeat the ordered timing rounds, use the primary procedure with this directory’s [qualification harness](qualify.clj). Extract the published comparison source to `baseline-agent-observation.clj` and the exact reuse source to `candidate-agent-observation.clj` in the scratch directory before launch. Use the parent folder’s fixture IDs and wire verifier. [Canonical wire archive](trace.json.gz) · [Tokenizer receipt](tokenizer-report.json)
