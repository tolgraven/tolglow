# Tolglow #1191 Linux clock microdiagnostic

The exact owner clock fired all 14 fixtureless scheduled actions on their specified sample. The baseline was late on nine actions and early on one. Both arms presented zero universe packets to the capture sink. For each adjacent-double check, the candidate reported a beat below the target at the immediately preceding representable timestamp and committed the action on the boundary itself. See [results](results.md) and the six [raw EDN files](data/).

Across four warmed workloads, the candidate added **2.9–5.0 µs of thread CPU time and 5.0–9.6 KB of allocation per tick** compared with the baseline medians. At 40 calls per second those CPU differences scale to approximately 0.12–0.20 ms of measuring-thread CPU per second. The probe ran without pacing, so this scaling uses the measured per-call cost and a nominal 40 Hz rate. Wall time is separate and varied with other jobs on the host. This is a manual-clock-path result on Linux x86-64. Whole-show frame deadlines, output latency and Apple hardware performance are outside its scope.

## Workloads

- Stable input uses 25 ms intervals. Integer jitter cycles through `[21 28 24 30 18 27 22 30]` in milliseconds. Fractional jitter cycles through `[21123 28219 24377 30231 18127 27119 22253 28551]` in microseconds. All three cycles average 25 ms.
- Tempo edits use integer jitter and cycle through 100, 150 and 120 BPM after every 200th sample. Each series starts at beat zero and 120 BPM. The measured driver applies the new BPM after sampling the old segment. The public probe submits that change through `:transport/set`.
- For each workload and JVM, four warm-up batches precede five measured batches. Each batch repeats a 4,096-tick input stream 32 times. The results table reports medians over ten measured batches per arm. The second JVM reverses the workload order. All runs use the [same CPU and JVM limits](sources.txt).
- The timed method calls the real owner `source-clock-model`, including source selection, transport advance and the candidate’s segment cursor. HotSpot `ThreadMXBean` reports allocations and CPU time for the caller alone. The harness also measures elapsed wall time around each batch. The public `tick!` and scheduler probe runs separately from the timed workloads.
- The fixtureless runtime uses an explicit empty rig and a local capture callback. The callback receives empty universe maps during ticks and shutdown. Raw `:sink-calls` counts the callbacks and `:captured-sends` counts the universe entries. The initial timed harness had a cleanup assertion that treated an empty callback as packet output. It ran after all timed rows had been written. The separate fixtureless runs and included reproduction count universe entries instead.

## Reproduce

Use Java 21 and obtain a dependency classpath file with `lein classpath` from a Tolglow checkout paired with the Afterglow revision in [sources.txt](sources.txt). Set the repository paths and classpath file when running the script from this package. The runner loads Git archives of both Tolglow revisions and the same paired Afterglow revision.

```sh
TOLGLOW_REPO=../tolglow \
AFTERGLOW_REPO=../afterglow \
CACHED_CLASSPATH_FILE=../jvm-classpath.txt \
bash run.sh b7e164ae694b0fe53d1537155fa392ece5416f01
```

The default output directory is `reproduced/`. With the JVM dependency classpath loaded, `clojure.main summarize.clj reproduced` formats the new records.
