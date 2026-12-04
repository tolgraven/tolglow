# Tolglow #912 refinement score cache

The live capture path validates extractor specs and calls `shape/advance-bank` before submitting immutable jobs to the serial worker. The worker calls `shape/finish-job` and stamps result readiness. The public offline replay calls the same two shape functions, with finish work inline. The published prepared-job replay uses the production worker and the same synthesis, block size, shape plans, and immutable jobs. It skips the live device read and decode, transport discontinuities, capture-manager side work, host admission, and pacing. The worker and fixture file hashes match master `2027358f71b484439cc622079afe369b8d194cc9`. [Live capture](https://github.com/tolgraven/tolglow/blob/2027358f71b484439cc622079afe369b8d194cc9/src/tolglow/audio/capture.clj#L337) · [Offline replay](https://github.com/tolgraven/tolglow/blob/2027358f71b484439cc622079afe369b8d194cc9/src/tolglow/audio_lfo.clj#L458) · [Published worker results](https://github.com/tolgraven/tolglow/tree/27f08060a859ad47e649ddc3b993587dfeda1032/worker-first-job)

The scratch candidate caches the lag scores from `refine-period` so interpolation can reuse them. The existing variadic `min-key` selects the lag, preserving its tie and NaN behavior. The reference is the pinned #973 guard, #1017 early exit, #1120 difference kernel and #1172 resampling stack. Its shape SHA-256 is `3ce6d505e07a3b693cffc1e04394e2ac625728413ac9d2b688cbf540c0699555`, matching an independent reconstruction in the published #1172 patch order. Both arms use the same worker, synthesized job arrays, callback order and timing wrappers. [Published recipe](https://github.com/tolgraven/tolglow/tree/191dc0953979155bd90a770bb156be7a91e18212)

## Results

- Both arms passed the 26 focused tests and 340 assertions in aggregate. The 2,406 direct refinement cases and 1,098 complete extraction maps across 99 fixture cells matched raw double bits. The 9,216 measured callbacks matched extraction, order, and metadata by ID. [Verification](verify.edn) · [Raw pairs](paired.edn)
- The first two delayed-synth bars at 70 and 180 BPM saved 11,850–17,964 squared-difference terms per six-job batch in refinement alone. In the first 70 BPM bar, bass and bass-fine each dropped from 44,178 to 40,596 terms, and sub dropped from 86,654 to 79,628. The full-band coarse search still evaluates 932,800 terms in each matched bar. [Operation counts](verify.edn)
- Two OpenJDK 21.0.13 JVMs, two visible processors each, warmed both arms and supplied 96 pairs per tempo and input bar. Median paired batch CPU savings were 41.335 µs and 9.253 µs. The pooled median was 15.760 µs with a middle half from −98.498 to +136.744 µs and 418 of 768 pairs favoring the candidate. Seven of eight cell medians favored the candidate. The 180 BPM first bar in JVM 2 was 2.403 µs slower. [Timing summaries](summary.edn)

The saved refinement work is deterministic. The CPU differences are small relative to the observed spread and the published tail delays. The next useful CPU check would time `refine-period` directly with the exact `:sub` and `:bass-fine` arguments from the 70 BPM delayed-synth bars 1 and 2. Those calls consistently reuse three lag scores. Replay the same operand arrays in both arm orders.

## Local replay

Use Bash, Git, and Java 21. Set `TOLGLOW_REPO` and `AFTERGLOW_REPO` to clones containing the revisions in `run.sh`. `TOLGLOW_EVIDENCE_REPO` optionally points to a separate clone containing the #1172 evidence revision. `JAR_CLASSPATH` is a colon-separated list containing Clojure 1.12.7, `spec.alpha`, and `core.specs.alpha`. These can come from the paired project's `lein classpath`. `JAVA_BIN` can select the JVM. `TMPDIR` can point to a RAM-backed directory. On a shared host, `REPLAY_LOCK` enables `flock` serialization. Copy the four replay files into a fresh directory before writing new results.

```sh
# Fetch the source and evidence references if they are missing from the clones.
git -C "$TOLGLOW_REPO" fetch origin \
  evidence/audio-lfo-difference-kernel-912 evidence/audio-912-resampling-2026-12-04 \
  refs/pull/973/head refs/pull/1017/head claude/audio-lfo-guard-drift-912 \
  2b0dbd45d3a52b8569ad0d9e6fb746122eb3946c
git -C "$AFTERGLOW_REPO" fetch origin b191f62a1a4f48bf97af9c85d461fa2254aa32e6
bash run.sh verify > verify.edn 2> verify.log
bash run.sh measure > paired.edn 2> paired.log
"${JAVA_BIN:-java}" -cp "$JAR_CLASSPATH" clojure.main summarize.clj paired.edn > summary.edn
```
