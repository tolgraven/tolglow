# Timeline desktop QA stock replay

The stock desktop replay used headless Chromium 156 with SwiftShader, a 1440 × 900 viewport at device scale 2, and the paired preview-only fixture recorded in the release receipt.

| Harness | 120 BPM sample | 96 BPM sample | Result |
| --- | ---: | ---: | --- |
| Merged section QA `f11de5c320e3508cf7dde0fac253db2ea85c763e` | 120.699 | 98.465 | 11 checks passed |
| Screenshot reorder `8825bce2365f3852337c5ff0163d77c97f4c5683`, first run | 116.295 | — | Three-percent tempo check failed |
| Screenshot reorder `8825bce2365f3852337c5ff0163d77c97f4c5683`, repeat | 120.528 | 95.828 | 11 checks passed |

The first candidate passed the preceding movement and step-spike guards. This run saved its tempo assertion but discarded its raw animation frame offsets on failure. The fitted rate, endpoints and separate read interval are unavailable for this sample.

The later receipt change at `edf5c3dcd85af30a339a39c707d66d14c4d4b070` records the raw CSS offsets, rAF times, actual browser read times, and separate endpoint and fitted rates before the motion assertions, with the existing report written after success or failure. All 21 focused tests passed. Its synthetic rate and spike regressions exercise the failure path while retaining the original gates. [Pinned assets](stock/recent-revisions.txt) · [Focused Node tests](receipt-tests/stock-trace-focused-node.log) · [Draft PR](https://github.com/tolgraven/tolglow/pull/1143)

## Fresh stock replay with failure receipts

Two fresh Chromium contexts passed all 11 stock desktop checks at harness `edf5c3dcd85af30a339a39c707d66d14c4d4b070`. The optimized Studio, owner and Afterglow pins and served hashes match the prior stock run. Both runs saved every frame and its two timestamps in the report.

| Run | Target BPM | Stock endpoint BPM | Actual-read endpoint BPM | Actual-read fit BPM | rAF / read interval (s) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Candidate | 120 | 119.936 | 120.019 | 120.653 | 3.016550 / 3.014450 |
| Candidate | 96 | 96.712 | 96.602 | 95.696 | 3.016545 / 3.019980 |
| Repeat | 120 | 119.226 | 118.635 | 119.656 | 3.016545 / 3.031570 |
| Repeat | 96 | 96.189 | 96.305 | 96.011 | 3.016550 / 3.012920 |

The repeat's 120 BPM transform changed from −135.24 to −224.31 CSS px. Its first rAF timestamp and read time were 4296.665 ms and 4301.630 ms. The final rAF timestamp and read time were 7313.210 ms and 7333.200 ms. Measuring the same endpoints on the read clock changes the rate by −0.591 BPM. The stock gate uses the rAF endpoint rate, and the synthetic failure tests exercise a rejected tempo and a genuine step spike separately. [First raw report](stock-trace/candidate.json) · [Repeat raw report](stock-trace/candidate-repeat.json) · [Exact repeat still](stock-trace/candidate-repeat-desktop-1440.png) · [Guard comparison](receipt-tests/stock-trace-guard-check.log)
