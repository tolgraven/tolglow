# Candidate look capture

Source revision `117e437f86596adc5b96d17428b07b754c551abe` with Afterglow `36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924`. Chromium served the optimized bundle built from identical Studio inputs on `3b1590dca263`. [Exact browser provenance](exact-browser/browser-source.txt) · [Bundle checksums](assets.sha256)

The captured rig used a virtual 120 BPM transport, an in-memory output sink, two moving heads, a PAR and a strip. The baseline is frame 2 at 125 ms. Studio displayed the exact REPL changes for the registered wash cue one bar ahead, and the HTTP endpoint returned both measurements. The actual launch then committed frame 4 at 2,125 ms. The packet matched all 512 forecast bytes, and the packet-derived look matched after accounting for the new committed frame number. Preview emitted zero packets. A preview with a future tick while paused returned `forecast-transport-stopped`. [Browser and DMX data](exact-browser/browser-and-dmx.json) · [Browser log](exact-browser/browser.log)

| Wash group | Baseline | Candidate and actual launch |
| --- | ---: | ---: |
| Lit fraction | 0 | 1 |
| Mean local level | 0 | 0.161 |
| Mean visible RGB | `[0, 0, 0]` | `[0, 0.251, 1]` |

The seven focused JVM namespaces ran 119 tests and 2,598 assertions without a failure on OpenJDK 21.0.13. The seeded test compared the following live packets, model digest, RNG, modulation and effect phase against an untouched owner. The mixed-rig request cost was measured independently in process on the source combined with the spatial look patch. The benchmark measures caller allocation and elapsed response time from one reader. It uses a capture sink and does not measure live frame deadlines. [JVM output](exact-jvm.log) · [Definition spacing](definition-spacing.log) · [Reader cost](independent-review/request-cost.log)

The replay alternates two genuine Chromium captures over 4.4 seconds. [Candidate screenshot](exact-browser/studio-candidate-look.png) · [Committed screenshot](exact-browser/studio-committed-candidate.png) · [Paused screenshot](exact-browser/studio-candidate-paused.png) · [Replay](exact-browser/studio-candidate-look-replay.gif)

The independent combined-tree check used look version 3 and passed 73 tests with 1,814 assertions. The check exercised the public REPL, Ring JSON and Transit, re-patching during a preview, refusal conditions, path operations and the bounded receipt. [Independent result](independent-review/merged-review.log)
