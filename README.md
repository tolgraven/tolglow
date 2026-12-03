# Direct agent luminance guard

Tolglow `70feb59ac020` is based on master `4d39a24905ad` and uses the existing Afterglow `b191f62a1a4f` dependency. `owner-guard.patch.gz` preserves the three review commits. The opt-in `:flash-guard?` runtime option starts this scope with the archived luminance window and area thresholds. The owner uses committed `:agent` launch provenance and the emission writer graph after solo, mute and layer selection. The limit runs after response and budget, before activity scoring.

The focused Leiningen run passed 72 tests and 1,426 assertions. The new tests cover the existing Blocks candidate on a 32-pixel target, a single-wash control, an unchanged human launch on the same target, human solo on the same patch, and an unrelated lighting scene that kept its sampled output. The same run exercised the existing effect selection, scenes, capacity, output response and post-effect suites. All captures used an in-memory sink.

The standalone replay captured 160 frames in each arm. The guarded large agent cue went from five bright rises per second to three, with 50 high samples changing from DMX byte 255 to 24 and one `:flash-guard` luminance event. The small agent cue and the large human cue matched their respective guard-off samples.

![Static plot of the red DMX byte samples for the small and large cues.](owner-pulse-trace.png)

[Slow annotation walkthrough of the same fixed traces](owner-pulse-explained.gif)

#836 remains open for broader agent influence, the saturated-red rule, fixture strobe-channel handling, admission and tempo rechecks, and qualification of the physical presentation path. This patch is a locally tested slice for independent review. XR8 conversion remains open. [Archived #897](https://github.com/tolgraven/tolglow/pull/897) · [Existing translated pulse fixture](https://github.com/tolgraven/tolglow/tree/e9f58f3c3d90da323d9001e04291d5caeabeebba) · [XR8 source fixture](https://github.com/tolgraven/tolglow/tree/49ef2ec4acb940484b96229f2317a1404cfa0267)

## Replay the retained fixture

Use Leiningen 2.13.1 and JDK 21 with the port commit in the Tolglow source checkout and Afterglow’s pinned commit in the paired repository. The command writes sampled packet data to `ported-packet-rows.edn`. `mapped-input.edn` and `master-packet-rows.edn` come from the earlier capture at the pinned evidence commit above.

```bash
TOLGLOW_GRAPH_ROOT=/path/to/tolglow \
AFTERGLOW_GRAPH_ROOT=/path/to/afterglow \
TOLGLOW_GUARD_REF=70feb59ac020e6f874600a84dfdeeff0e1cd924f \
bash run-capture.sh
```

## Review follow-up

The original review found three failures on small synthetic RGB rigs derived
from the in-memory owner harness. The corrected owner carries shared-dimmer
provenance to its children, excludes known zero MAX and ADD blends from guard
ownership, and counts each head once in a concurrent crossing window. It also
retires incomplete crossings on repatch and keeps ordinary response assignment
unchanged. [Independent review](https://github.com/tolgraven/tolglow/pull/1110#pullrequestreview-6176152842)

The budget still allocates against the original request. After a hold its report
uses the delivered bytes for estimated watt usage and active or shed sources.
This proof uses synthetic fixture capacity. Physical calibration, broader blend
attribution and XR8 remain open.

`review-capture.clj` runs each of the three reviewer cases twice, with the guard
off and on, for 48 ticks per arm. Replay the original and corrected versions
with the same paired Afterglow pin and capture script.

| Scenario | Packets changed by the original guard | Packets changed by the corrected guard |
| --- | ---: | ---: |
| Human pulse with a zero MAX agent write | 9 | 0 |
| Agent pulse on a shared dimmer | 0 | 9 |
| Repeated rises on one of eight heads | 8 | 0 |

![Static measurements from matching guard-off and guard-on captures in the original and corrected drafts.](review-captures.png)

Leiningen passed **123 tests and 2,144 assertions** on the corrected head with
Afterglow `b191f62a1a4f`. The held shared-dimmer frames changed eight child
emitters while the shared dimmer and bystander bytes stayed the same. The
receipt also covers unchanged guard-off response ownership, a repatch between
crossings, and the budget report’s delivered-byte accounting.
[Tests](review-focused.log) · [Original capture](review-original.log) · [Corrected capture](review-corrected.log)

```bash
export TOLGLOW_GRAPH_ROOT=/path/to/tolglow
export AFTERGLOW_GRAPH_ROOT=/path/to/afterglow
TOLGLOW_GUARD_REF=70feb59ac020e6f874600a84dfdeeff0e1cd924f \
  bash run-capture.sh --review "$PWD/review-original.csv"
TOLGLOW_GUARD_REF=4d1425cde3bcca8fba916221f8d14ca72b5198aa \
  bash run-capture.sh --review "$PWD/review-corrected.csv"
python3 plot-review.py
```
