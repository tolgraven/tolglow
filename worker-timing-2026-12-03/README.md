# Where the six-shape publication time went

Six audio-shaped LFOs closed together on every measured bar. Each of four complete bars published all six results at 70 BPM and again at 180 BPM. A 180 BPM warm-up is retained separately. The probe ran the stock real-time capture-budget harness and its production shape worker. It samples JVM thread CPU time inside each pitch-analysis job, timestamps the submit call, the start/end of each job and the worker's existing per-shape publication stamp. It also retains each bank update's CPU time. The bank-only measure excludes input copy and handoff.

| Slowest measured batch | Submit to first job | Worker CPU inside six jobs | Elapsed inside jobs in excess of thread CPU | Between jobs and instrumentation | Submit to final result |
| --- | ---: | ---: | ---: | ---: | ---: |
| 70 BPM, second bar | 1.57 ms | 9.94 ms | 32.97 ms | 0.23 ms | 44.70 ms |
| 180 BPM, second bar | 30.17 ms | 9.58 ms | 16.02 ms | 0.24 ms | 56.01 ms |

At 180 BPM the fastest of four batches reached its final result in 15.51 ms with 10.03 ms of worker CPU. The slowest used slightly less CPU and spent 30.17 ms before its first job started. At 70 BPM the largest delay was inside the job spans, where elapsed time exceeded CPU time charged to that thread. The measurements cannot distinguish OS scheduling, GC pauses and other off-CPU time within those spans. The first dispatch interval also includes the handoff itself and its instrumentation. The stock aggregate starts just before that handoff and reports 44.75 and 56.08 ms maxima.

This is an instrumented Linux diagnostic on shared compute, with OpenJDK 21, two JVM-visible processors and tier-1 compilation. Other builds were active and the cgroup had four CPU equivalents. It is not a measurement of an idle physical Mac, and there is no baseline/candidate speed comparison here. The shipping sources were unchanged. The issue's quiet matched physical gate remains open.

## Reproduce

Use the Tolglow source at `b96abf86113e372d8dd25c67d82bb541ae0f6438` with `AFTERGLOW_ROOT` pointing to Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`. Set `report` to the absolute path of this evidence directory. Choose a new output file for every run. From the Tolglow project run

```sh
out=$(mktemp)
lein trampoline run -m clojure.main "$report/probe.clj" "$out"
lein trampoline run -m clojure.main "$report/summarize.clj" "$out"
```

The raw EDN has one map per tempo and phase. Each row keeps the individual jobs in actual execution order. The summarizer checks ordering and reports interval components in milliseconds. Clojure's time comparisons use the same monotonic clock across both threads. This probe uses synthetic PCM and opens no device.
