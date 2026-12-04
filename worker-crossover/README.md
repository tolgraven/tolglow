# Tolglow #912 first-submission crossover

This is the original #1120 Naut trace stack, with the staged timing overlay from `57d9f5b1633e3e3e62e77249ba163414bca3ce75` applied to the worker in an extracted RAM directory. `run.sh` pins the Tolglow base `2b0dbd45d3a52b8569ad0d9e6fb746122eb3946c`, guard `2950ad24ec00780a8f7cff36057b080910c923a8`, early YIN `8c2698200af525b07de84ae9cda92b42d3c83fb3`, integration and #1120 difference patches from `1298e9a4c31ae19416ea4f7ed0e1f8203dc5baf5`, QA `6901c0808131b95a98b830dc3c56980b455f3d16`, and Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. This stack predates the #1172 resampling change. [Pinned Naut trace recipe](https://github.com/tolgraven/tolglow/tree/57d9f5b1633e3e3e62e77249ba163414bca3ce75)

The input helper and archived Naut stage rows come from evidence revision `191dc0953979155bd90a770bb156be7a91e18212`. The helper reconstructs the original delayed-synth fixture at 48 kHz with 480-frame blocks and retains the six prepared jobs for completed bars 1 and 2 at 70 and 180 BPM. Every input's sample bits and job fields are hashed. Both existing Naut runs agree with the expected ordered ID, sequence and status vectors for all four inputs. Every measured callback is compared with the direct production extraction for the exact same job. This checks the complete extraction, raw double bits, callback order and original metadata after removing readiness and the trace-only metadata. [Input preparation](https://github.com/tolgraven/tolglow/blob/191dc0953979155bd90a770bb156be7a91e18212/probe.clj)

Each measurement JVM warms a separate worker with 128 batches over both tempos and both bars. Each measured pair uses two fresh workers. One receives bar 1 then bar 2, and the other receives bar 2 then bar 1. Pair order and tempo order are alternated. The two 40 ms runs begin in opposite orders and each contain 16 such pairs per tempo. The third run contains three pairs per tempo. Its idle is one 4/4 bar, approximately 3.429 seconds at 70 BPM and 1.333 seconds at 180 BPM. The gap starts immediately before sleeping and is recorded per submission. The reused arm sleeps after the previous batch has returned all six ready callbacks. Timing for the handoff starts just before the real worker's `:submit!`, without the PCM producer or playback pacing. The run uses stock job admission and callback order.

The stock worker ready stamp and the archived timestamps separate handoff-to-acquire, acquisition-to-first-entry, finish thread CPU, finish wall time and gaps. A JFR recording captures compilation and GC pause events. Rows report temporal overlap based on an `Instant`/monotonic-clock anchor and retain anchor drift. A compilation event can overlap a shape on a different thread. Instrumentation, the shortened idle in the main runs, warm JVM state, and shared Linux scheduling limit interpretation. The wall numbers describe this diagnostic. The independent stock Naut replay remains the 5.8 ms acceptance measurement. [Stock timing queue](https://github.com/tolgraven/tolglow-ci/issues/1#issuecomment-7399686057)

## Results

The three isolated OpenJDK 21.0.13 JVMs used two visible processors and a 768 MiB heap on shared Linux. All 1,680 measured callbacks across 280 six-job batches matched the ordered reference extractions, including raw double bits and metadata. Each short-gap cell contains 16 matched pairs. Each full-bar cell contains three.

| Run | 70 BPM bar 1 | 70 BPM bar 2 | 180 BPM bar 1 | 180 BPM bar 2 |
| --- | ---: | ---: | ---: | ---: |
| 40 ms gap, JVM 1 | −0.072 ms | −0.094 ms | −0.140 ms | +0.101 ms |
| 40 ms gap, JVM 2 | −0.192 ms | +0.073 ms | +0.010 ms | −0.047 ms |
| Full-bar gap | +0.112 ms | −0.378 ms | +0.093 ms | +0.170 ms |

Each cell reports the paired median six-job finish CPU for fresh workers minus reused workers on the same input. Neither first submission nor first-bar input produced a repeatable increase under these conditions. In the short-gap runs, the full-band job’s same-input fresh-minus-reused medians ranged from −0.187 to +0.022 ms. The small full-bar comparison shows substantial trial-to-trial variation. [Per-condition summaries](summary.txt)

In the second 40 ms run, the slowest batch took 24.080 ms on a reused worker at 180 BPM for bar 1. It spent 1.328 ms before acquisition and 19.940 ms of CPU finishing its six jobs. A fresh worker running bar 2 took 19.492 ms at the same tempo. No recorded compilation or GC-pause events overlapped those two batches. Compilation overlapped 118 of the 280 measured batches and no recorded GC pause overlapped a batch. The trace leaves the cause of the CPU variation open. [First 40 ms run](short-1.jsonl) · [Second 40 ms run](short-2.jsonl) · [Full-bar gap](bar-gap.jsonl)

## Reproduce

Set `TOLGLOW_REPO` and `AFTERGLOW_REPO` to clones containing the pinned commits. The Tolglow evidence branches carry the input, integration and timing recipes. Fetch them and the draft history if the pinned revisions are missing. The launcher uses Java and Leiningen from `PATH` by default. It can also use `JAVA_BIN`, `LEIN_BIN`, or a supplied `JAR_CLASSPATH` containing the colon-separated dependency JARs. Set `LEIN_OFFLINE=1` to resolve the pinned Leiningen classpath from a populated cache.

The launcher extracts to `CROSSOVER_TMPDIR` or the system temporary directory. Use a RAM-backed directory when matching the cloud setup. Set `CROSSOVER_LOCK` to a shared timing lock file on hosts with `flock`. The launcher runs each JVM sequentially. `run.log` preserves SHA-256 values for the assembled shape, original worker and QA source, followed by the instrumented worker.

```sh
git -C "$TOLGLOW_REPO" fetch origin \
  evidence/audio-912-resampling-2026-12-04 evidence/audio-lfo-worker-stages-912 \
  evidence/audio-lfo-difference-kernel-912 refs/pull/973/head refs/pull/1017/head \
  claude/audio-lfo-guard-drift-912 2b0dbd45d3a52b8569ad0d9e6fb746122eb3946c
git -C "$AFTERGLOW_REPO" fetch origin b191f62a1a4f48bf97af9c85d461fa2254aa32e6
out=$(mktemp -d)
bash run.sh smoke > "$out/smoke.jsonl" 2> "$out/smoke.log"
CROSSOVER_OUT="$out" bash run.sh measure 2> "$out/run.log"
python3 summarize.py "$out" > "$out/summary.txt"
```
