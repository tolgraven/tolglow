# Tolglow #912 first-job profiling replay

The published first-submission crossover showed a large `:bass` CPU outlier and a separate large `:full` outlier. `:bass` always occupied the first worker slot. This profiling replay holds the prepared jobs and worker lifecycle fixed while swapping the first and third slots. [Earlier crossover](https://github.com/tolgraven/tolglow/tree/aa01b3f1aa9d04b677cc9aaf88a383e42331154c/worker-crossover)

The standard callback order is `:bass`, `:bass-fine`, `:full`, `:low-mid`, `:mid`, `:sub`. The diagnostic swap publishes `:full`, `:bass-fine`, `:bass`, `:low-mid`, `:mid`, `:sub`. The other four ordinals stay fixed. Both arms take the same branch on a warmed worker. The original serial finishing, semaphore, callback path and ready timestamp sit under the published worker timing overlay. The patch only applies to an extracted worker copy and selects a permutation before the first finish call. It intentionally changes callback order in the swapped arm. [Diagnostic overlay](diagnostic-order.patch)

The exact #1120 Naut stage stack uses the pinned #973 guard, #1017 YIN, paired Afterglow and #1120 difference-kernel patch. It reconstructs the same four first- and second-bar delayed-synth job batches at 70 and 180 BPM and checks their sample/field hashes against the published crossover manifest. All measured callbacks must match the direct production extraction by ID, including raw double bits and original job metadata. The script also checks each arm's callback order and monotonic serial readiness before reporting its measurements. The files record input, arm, trial chronology, actual slot, finish CPU and wall time, handoff-to-acquire, acquisition-to-first-entry, and readiness separately.

Each independent JVM uses one worker for the 128 warmup batches and the measured batches. A 40 ms gap follows the completion of each measured batch before the next handoff. There are 48 paired comparisons per tempo and bar per JVM. The arm order alternates within each input, and the chronological rotation starts at a different input on the second JVM. Compilation and GC-pause events are recorded through JFR and matched by temporal overlap. The timing instrumentation and prepared inputs leave this as a profiling diagnostic. The stock paced acceptance replay remains separate.

## Results

OpenJDK 21.0.13 used two visible processors and a 768 MiB heap on shared Linux. All 4,608 measured callbacks across 768 batches matched the complete reference extraction and metadata by ID, including raw double bits. Every standard-arm batch preserved the original callback order. Every swapped-arm batch followed the intended first-third exchange. The smoke run independently passed 96 callbacks. [Smoke rows](smoke.jsonl)

| Comparison | Paired median | Middle 50% | Pairs with a positive difference |
| --- | ---: | ---: | ---: |
| `:bass` first minus third | +0.073 ms | +0.029 to +0.141 ms | 333 of 384 |
| `:full` first minus third | +0.060 ms | −0.093 to +0.208 ms | 242 of 384 |
| `:bass-fine` swapped minus standard, slot 2 in both | +0.015 ms | −0.046 to +0.065 ms | 217 of 384 |
| Batch finish CPU, swapped minus standard | +0.000 ms | −0.307 to +0.219 ms | 192 of 384 |

Both bands had a positive first-minus-third median in each of the eight JVM, tempo and bar conditions. The modest first-slot cost coexisted with much larger CPU tails in other slots. Relative to the same JVM, exact input, and order median, `:bass` reached +12.208 ms in slot 3, `:full` reached +18.069 ms in slot 3, and `:bass-fine` reached +16.983 ms in its fixed slot 2. The largest observed finish call was 88.618 ms CPU for `:full` in slot 1. [Slot 3 bass](ordinal-1.jsonl#L272) · [Slot 3 full](ordinal-1.jsonl#L353) · [Fixed slot bass-fine](ordinal-1.jsonl#L325) · [Largest finish call](ordinal-1.jsonl#L335)

JVM 1 had 82 batches over 5.8 ms wall time and 38 with finish CPU alone over 5.8 ms. JVM 2 had six and one, respectively. Another batch reached 63.415 ms wall with 48.934 ms from worker acquisition to first entry and only 5.183 ms of finish CPU. JFR recorded compilation overlap with 206 of the 768 batches and no overlapping GC pauses. Neither that delayed-first-entry row nor the largest finish-call row overlapped either recorded event. The shared Linux jitter remains unexplained. [Delayed first entry](ordinal-1.jsonl#L366) · [Complete summary](summary.txt) · [JVM 2 rows](ordinal-2.jsonl)

## Reproduce

Set `TOLGLOW_REPO` and `AFTERGLOW_REPO` to clones containing the revisions in the launcher. The input evidence defaults to the Tolglow clone. `TOLGLOW_EVIDENCE_REPO` can point to a separate clone of the evidence branch. Use Java and Leiningen from `PATH` or set `JAVA_BIN`, `LEIN_BIN` or a colon-separated `JAR_CLASSPATH`. `LEIN_OFFLINE=1` uses a populated Lein cache. Set `CROSSOVER_TMPDIR` to a RAM-backed directory to match the cloud setup. `CROSSOVER_LOCK` enables a shared `flock` for serial execution.

```sh
# Fetch missing evidence and draft revisions if needed.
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
