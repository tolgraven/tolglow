# Tick observation token qualification

The five-hold tick snapshot fell from 834 to 694 tokens. The snapshot with 320 active holds fell from 928 to 718. The seeded 2023 red-show snapshot stayed at 684 tokens with identical wire JSON.

![Measured tick snapshot token counts before and after, with complete dense readback by page](measured.png)

![Trace animation showing the five-held-wash tick snapshot and continuation page sharing frame, token and digest](tick-continuation.gif)

## Matched committed states

| Workload | Frame | Exact tokens before | Exact tokens after | Weighted estimate after | Running rows inline before → after |
| --- | ---: | ---: | ---: | ---: | ---: |
| 2023 red show, seed 217 | 33 | 684 | 684 | 700 | 1 → 1 |
| Four washes, four holds | 9 | 781 | 694 | 723 | 4 → 2 |
| Five washes, five holds | 11 | 834 | 694 | 728 | 5 → 2 |
| Six washes, six holds | 13 | 881 | 699 | 727 | 6 → 2 |
| 96 washes, 320 holds | 27 | 928 | 718 | 745 | 6 → 2 |

All 23 sampled candidate tick snapshots stayed at or below 800 measured tokens on both configured pilots. The weighted check guides pagination. The dense snapshot’s retained basis recovered all 96 running instances and 320 holds. The five-hold case returned 3 running rows in a 369-token continuation. The five-hold and dense edits produced 317- and 288-token deltas that rebuilt the corresponding fresh snapshot sections and digest. The sampled compact and full snapshots were byte-identical to their paired baselines. Alpha-heavy and digit-heavy UUIDs gave the same tick layout and content digest in both held cases.

The harness exercised actual owner commands with a capture sink and one worker. It projected the same committed model, frame, runtime ID and session through each source revision. The pilot tokenizers returned identical counts for 61 Draft 2020-12 schema-valid wire envelopes. Counts cover the exact UTF-8 observation wire and exclude chat framing and inference.

## Observer CPU time

The local JDK 21 process used Tier 1 compilation, made 32 warmup reads and recorded 80 timed reads per path on one thread. The figures cover projection and sizing of the observation, including serialization for the fit checks, with committed states supplied from the same owner run. CPU milliseconds describe this workload on the Linux host. [Raw CPU and wall timings](worker-timing.json)

| Read | Before median / p95, ms | After median / p95, ms |
| --- | ---: | ---: |
| 2023 red show snapshot | 1.27 / 1.82 | 2.26 / 3.61 |
| Five-hold snapshot | 2.36 / 3.40 | 9.62 / 15.13 |
| Five-hold delta | 3.47 / 5.05 | 8.52 / 12.29 |
| 320-hold snapshot | 106.04 / 151.68 | 297.85 / 429.03 |
| 320-hold delta | 139.98 / 179.21 | 301.27 / 422.33 |

The dense sample’s median observer CPU time rose by about 192 ms for snapshots and 161 ms for deltas. A separate layout-reuse experiment is investigating this cost.

## Source pins

- Before, observation source blob `51cabfbe56a58746a60316d43307178ea85a7cd9` at `6fc2d04f9ce0deb5dabf006ed931a3f3c7abec77`. [#1224](https://github.com/tolgraven/tolglow/pull/1224)
- After, observation source blob `b76a8a9c169e7ace52c0a1c4ce11b331825f480d` at `a58c224638d5457fa17b20cfdb0179bdc9d5de98`.
- Afterglow CI source pin `66dde0b4e195f4138329d03d5c455d1dffe2c59f`. Observation schema blob `63d6642e67d55fd986238a4b90348c9c31c528f8`.
- The phone-pilot tokenizer revision is `2e1fd397ee46e1388853d2af2c993145b0f1098a` and the Mac-pilot tokenizer revision is `c03e6d358207e414f1eca0bb1891e29f1db0e242`. Both tokenizer files match SHA-256 `c0382117ea329cdf097041132f6d735924b697924d6f6fc3945713e96ce87539`. [Full model pins](model-pins.json)

## Reproduce

To check the published wire counts, install `tokenizers==0.22.2` and `jsonschema` in an isolated environment. Point the verifier to the two cached tokenizer directories and use the schema from the tested checkout. The PNG renderer uses Matplotlib. The GIF renderer uses Pillow and DejaVu Sans.

```sh
TOL849_TOKENIZER_CACHE=/path/to/tokenizer-cache python measure.py \
  --trace trace.json.gz --schema /path/to/tolglow/resources/agent/observation.schema.json \
  --output counts.json
python plot.py counts.json measured.png --candidate b76a8a9c169e
python animate-five-washes.py trace.json.gz counts.json tick-continuation.gif
```

To replay the owner workloads, use JDK 21 and the candidate Tolglow checkout with the pinned Afterglow source. Create a scratch copy of the fixture IDs and extract the previous projection from Git.

```sh
scratch=$(mktemp -d)
cp /path/to/evidence/fixture-ids.json "$scratch/"
git show 6fc2d04f9ce0deb5dabf006ed931a3f3c7abec77:src/tolglow/agent_observation.clj > "$scratch/baseline-agent-observation.clj"
AFTERGLOW_ROOT=/path/to/afterglow lein classpath > "$scratch/classpath"
TOL849_PROOF_DIR="$scratch" java -Djava.awt.headless=true -XX:ActiveProcessorCount=2 \
  -XX:TieredStopAtLevel=1 -Xms64m -Xmx672m -cp "$(cat "$scratch/classpath")" clojure.main /path/to/evidence/qualify.clj
```

The replay emits `trace.json` in the scratch directory. The SHA-256 of the measured wire archive before compression is `7f9b0c93945417420718697c70d87ed93a25540781ee3f318ed3a3239dd372a7`. [Envelope counts and validation receipt](tokenizer-report.json)
