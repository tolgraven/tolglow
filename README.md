# Installed rich colour compositor capture

The capture runs Tolglow `8614025ae58d496b9a1fa56b96f9595a8f205941` through its stock `typed-layers-host-test` show fixture, with the rich output option and two show workers. The fixture contains 192 RGB pixels split across Art-Net universes 1 and 2 and a white-only fixture in universe 9. It launches the animated wash and each modifier through the normal show runtime. The capture sink checks one complete current-tick send, every expected universe, the ArtDMX length and universe fields, and a white-channel drive of 102. The helper also checks that each cue stays active without show or effect faults.

The reference run uses Afterglow `b17bd35872e738fc4befb95d04f00c369b153d16`. It runs the general compositor and the default typed setting for all seven stock cases. The candidate run repeats that comparison against the installed Afterglow change. It checks route metadata, exact Clojure equality of the full rich fixture value maps and target order, and byte equality of each full 530-byte ArtDMX packet. The candidate's general output digests must match the pinned Afterglow general output digests. With the candidate installed, the two keyhole cases also run each compositor twice in general, typed, typed, general order, with a fresh show for each 40-tick pass. The two untimed 40-tick runs before each set serve as warmup and reference.

Timing spans the synchronous `show/tick!` call and in-memory ArtDMX publication. The timer calls the installed public function directly. Capture assertions, parity checks and hashing run outside the stopwatch. Logical timestamps advance by 25 ms. The JVM runs on Linux with JDK 21, two JVM-visible processors, a 1,100 MiB heap limit and tiered compilation capped at level 1. Times use nearest-rank percentiles, so p99 for a 40-tick pass is its maximum. The timing measures synchronous frame capacity with this test rig. Production deadlines, pacing, physical network output and device timing require a target-host run.

## Results

Afterglow `88740466bd860c26158aac2369a269d41811e64c` used the typed compositor for every frame in all seven rich cases. Its rich fixture values, target order and complete ArtDMX packets matched its general route across 280 untimed and 320 timed comparisons. The untimed runs also matched the pinned baseline digests. The two keyhole opacities changed the captured wash RGB on every saved frame, and the white-only fixture measured 102 throughout. [Baseline digests](baseline.edn) · [Candidate results and raw timings](candidate.edn) · [Capture checksums](capture/SHA256SUMS)

The installed typed path finished 158 of 160 measured keyhole ticks within 25 ms. The general path finished 0 of 160 within 25 ms. The first 60% typed pass included a 69.12 ms tick.

| Keyhole opacity | Pass | Compositor | p50 (ms) | p95 (ms) | p99 (ms) | Within 25 ms |
| --- | ---: | --- | ---: | ---: | ---: | ---: |
| 100% | 1 | General | 31.41 | 40.11 | 49.35 | 0/40 |
| 100% | 2 | Typed | 12.18 | 18.69 | 23.68 | 40/40 |
| 100% | 3 | Typed | 11.75 | 15.30 | 25.61 | 39/40 |
| 100% | 4 | General | 30.50 | 39.87 | 43.48 | 0/40 |
| 60% | 1 | General | 30.35 | 40.31 | 44.78 | 0/40 |
| 60% | 2 | Typed | 12.28 | 18.38 | 69.12 | 39/40 |
| 60% | 3 | Typed | 11.13 | 13.71 | 24.69 | 40/40 |
| 60% | 4 | General | 29.32 | 35.69 | 38.07 | 0/40 |

## Replay

Run the following with local Git checkouts that contain the source revisions listed in `baseline.edn` and `candidate.edn`. Leiningen uses its local dependency cache in offline mode. The runner extracts only the required source trees to `/dev/shm` by default. `TOLGLOW_EVIDENCE_TMPDIR` selects a different extraction location and `TOLGLOW_EVIDENCE_LEIN` selects a Leiningen executable.

```sh
bash run.sh "$TOLGLOW_REPO" "$TOLGLOW_SHA" "$AFTERGLOW_REPO" "$BASELINE_SHA" baseline > baseline.edn
bash run.sh "$TOLGLOW_REPO" "$TOLGLOW_SHA" "$AFTERGLOW_REPO" "$CANDIDATE_SHA" candidate baseline.edn capture > candidate.edn
```

The optional `capture` directory receives `keyhole.artdmx`, `keyhole-translucent.artdmx` and `wash.artdmx`. A copy of each recorded stream is included here. Each file contains 40 frames in logical tick order, with each frame holding the complete 530-byte packets for universes 1, 2 and 9 in that order. The matching packet SHA-256 digest in the EDN rows covers the entire sequence. The rich-state digest covers UTF-8 Clojure renderings of ordered `[target-order values]` vectors, with nested maps sorted and a newline after each frame. [Tolglow #908](https://github.com/tolgraven/tolglow/issues/908)
