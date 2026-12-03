# Timeline desktop QA stock replay

The stock desktop replay used headless Chromium 156 with SwiftShader, a 1440 × 900 viewport at device scale 2, and the paired preview-only fixture recorded in the release receipt.

| Harness | 120 BPM sample | 96 BPM sample | Result |
| --- | ---: | ---: | --- |
| Merged section QA `f11de5c320e3508cf7dde0fac253db2ea85c763e` | 120.699 | 98.465 | 11 checks passed |
| Screenshot reorder `8825bce2365f3852337c5ff0163d77c97f4c5683`, first run | 116.295 | — | Three-percent tempo check failed |
| Screenshot reorder `8825bce2365f3852337c5ff0163d77c97f4c5683`, repeat | 120.528 | 95.828 | 11 checks passed |

The first candidate passed the preceding movement and step-spike guards. This run saved its tempo assertion but discarded its raw animation frame offsets on failure. The fitted rate, endpoints and separate read interval are unavailable for this sample.

The later receipt change at `edf5c3dcd85af30a339a39c707d66d14c4d4b070` records the raw CSS offsets, rAF times, actual browser read times, and separate endpoint and fitted rates before the motion assertions, with the existing report written after success or failure. All 21 focused tests passed. Its synthetic rate and spike regressions exercise the failure path while retaining the original gates. [Pinned assets](stock/recent-revisions.txt) · [Focused Node tests](receipt-tests/stock-trace-focused-node.log) · [Draft PR](https://github.com/tolgraven/tolglow/pull/1143)
