# Agent observation token counts

The pinned tokenizer counts pass the profile caps for all six sampled snapshot
and delta envelopes. The replayed compact rig block uses 1,171 tokens against
its 800-token section budget. The full long Unicode goals block uses 662
tokens against its 600-token section budget. The current UTF-8 estimate fits
both blocks at 793 and 470 respectively. [Issue #849](https://github.com/tolgraven/tolglow/issues/849) · [Goals #857](https://github.com/tolgraven/tolglow/issues/857)

## Source and method

- Tolglow projection and fixtures at `24db9f700fccfd2c376e7e478d4854ab449fcfe1`.
  Afterglow at `c1e1e216f964eb74882ae6bc77d393f8455c13a9`.
  [Tolglow](https://github.com/tolgraven/tolglow/commit/24db9f700fccfd2c376e7e478d4854ab449fcfe1) · [Afterglow](https://github.com/tolgraven/afterglow/commit/c1e1e216f964eb74882ae6bc77d393f8455c13a9)
- The harness used the in-repository R1o red show on the 2023 gig rig and the
  seeded auto configuration (217). It stepped the real owner every 125 ms
  with one effect worker and a capture sink. It acknowledged each compact
  observation until the first `grid:bar` wake and checked reconstruction
  against a fresh observation. A second runtime used the existing goals
  regression inputs: `Warm`, 600 copies of `é`, and `Cool`, with the long goal
  changed to 600 copies of `ç`. The read handle fixes the otherwise random
  runtime ID at UUID width. Two separate JDK 21.0.13 runs emitted the same
  bytes. The trace covers the deterministic fixture run.
  [Capture harness](../../../dev/tolglow/qa/observation_tokenizer_trace.clj)
- Master manifest at `6a3e999754ec9b90b051b071994ae33a783d6812` pins
  phone-pilot `Qwen/Qwen2.5-Coder-1.5B-Instruct@2e1fd397ee46e1388853d2af2c993145b0f1098a`
  and mac-pilot `Qwen/Qwen2.5-Coder-7B-Instruct@c03e6d358207e414f1eca0bb1891e29f1db0e242`.
  Each revision supplied the same verified hashes, with
  `tokenizer.json` at `c0382117ea329cdf097041132f6d735924b697924d6f6fc3945713e96ce87539`
  and `tokenizer_config.json` at `959e7f1d9a1b7641a6d6ce05ca97b75c7894fcb66cbe5a040406458fb1128ee4`.
  [Model-lab manifest](https://github.com/tolgraven/tolglow/blob/6a3e999754ec9b90b051b071994ae33a783d6812/dev/model-lab/models.json)
- Both tokenizers processed exact UTF-8 wire JSON with `tokenizers==0.22.2`
  on cloud Linux and agreed on every count. `jsonschema==4.25.1` validated all
  seven envelopes with Draft 2020-12. Counts exclude chat templates, role
  delimiters, and special tokens. The run downloaded tokenizer files only and
  excludes model loading, inference, and device performance.
  [Counting script](../../../dev/model-lab/observation_tokens.py) · [Wire schema](../../../resources/agent/observation.schema.json)

## Envelope counts

| Envelope | Frame | UTF-8 bytes | Estimated tokens | Measured tokens | Profile cap |
| --- | ---: | ---: | ---: | ---: | ---: |
| Red show compact snapshot | 32 | 4,773 | 1,591 | 2,093 | 4,000 |
| Red show compact bar-crossing delta | 33 | 1,402 | 468 | 623 | 4,000 |
| Unicode goals compact snapshot | 4 | 4,816 | 1,606 | 2,091 | 4,000 |
| Unicode goals full snapshot | 4 | 6,181 | 2,061 | 2,745 | 12,000 |
| Unicode goal page, one row | 4 | 1,658 | 553 | 828 | Uncapped |
| Goal edit compact delta | 6 | 674 | 225 | 326 | 4,000 |
| Goal edit tick delta | 6 | 507 | 169 | 262 | 800 |

The compact Unicode case sends its first of three rows inline and marks the
continuation. The explicit page sends the full 600-code-point row. Its
standalone rows array uses 622 tokens. Editing the paged goal changes the
block digest and adds `block:goals` to both delta wake arrays.

## Section counts

Counts encode each canonical section value independently. Delta columns show
the sections after applying the delta to the held base. The sections are
measured separately from the full wire envelope, so additivity does not
apply.

| Section | Compact budget | Red snapshot | Red after bar delta | Unicode snapshot | Unicode after edit | Full budget | Unicode full |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| rig | 800 | **1,171** | **1,171** | **1,171** | **1,171** | 2,400 | 1,202 |
| catalog | 1,000 | 276 | 276 | 276 | 276 | 3,000 | 276 |
| goals | 200 | 1 | 1 | 54 | 55 | 600 | **662** |
| clock | 90 | 84 | 79 | 84 | 84 | 270 | 84 |
| run | 300 | 70 | 59 | 34 | 34 | 900 | 34 |
| sched | 250 | 58 | 58 | 58 | 58 | 750 | 58 |
| audio | 120 | 5 | 5 | 5 | 5 | 360 | 5 |
| signals | 40 | 1 | 1 | 1 | 1 | 120 | 1 |
| look | 400 | 146 | 162 | 129 | 129 | 1,200 | 145 |
| budgets | 100 | 38 | 38 | 38 | 38 | 300 | 38 |
| humans | 60 | 10 | 10 | 10 | 10 | 180 | 10 |
| agents | 40 | 1 | 1 | 1 | 1 | 120 | 1 |
| feedback | 40 | 1 | 1 | 1 | 1 | 120 | 1 |

Grouping and encoding the change lists by their top-level path gives the
bar-crossing delta 48 tokens for clock, 297 for look, and 49 for run. The
Unicode compact edit has 29 for clock, 63 for goals, and 11 for look. The
Unicode tick edit has 29 for clock and 11 for look, with goals in the envelope
block digest and wake.

## Reproduce

From the evidence branch root, use the committed trace to rerun validation and
counts. The counting script uses model-lab's checksum-locked download helper.
[Compressed trace](trace.json.gz)

```sh
qa_dir=$(mktemp -d)
python3 -m venv "$qa_dir/venv"
"$qa_dir/venv/bin/pip" install -r dev/model-lab/tokenizer-requirements.txt jsonschema==4.25.1
curl -fsSL https://raw.githubusercontent.com/tolgraven/tolglow/6a3e999754ec9b90b051b071994ae33a783d6812/dev/model-lab/models.json \
  -o "$qa_dir/master-models.json"
cmp dev/model-lab/models.json "$qa_dir/master-models.json"
gzip -dc docs/benchmarks/agent-observation-tokenizers/trace.json.gz > "$qa_dir/trace.json"
"$qa_dir/venv/bin/python" dev/model-lab/observation_tokens.py "$qa_dir/trace.json" \
  resources/agent/observation.schema.json "$qa_dir/tokenizer-cache" \
  --manifest "$qa_dir/master-models.json" > "$qa_dir/report.json"
sha256sum "$qa_dir/trace.json" "$qa_dir/report.json"
```

Expected SHA-256 for the uncompressed trace is
`cf413aa5dfd63fcc286f61fb53213d92a47dbf6790dc3d32ff10aace597a6070`.
Expected SHA-256 for the report is
`551e74b67618e11117ff42fbc6717d65c0074f3e0938b943047d237798e871be`.

To regenerate the trace, use JDK 21 and an Afterglow worktree at the pin listed
above.

```sh
export AFTERGLOW_ROOT=/path/to/paired/afterglow
test "$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)" = c1e1e216f964eb74882ae6bc77d393f8455c13a9
lein run -m tolglow.qa.observation-tokenizer-trace "$qa_dir/trace-regenerated.json"
cmp "$qa_dir/trace.json" "$qa_dir/trace-regenerated.json"
```
