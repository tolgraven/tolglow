# Early YIN exit for six-LFO publication

Tolglow `8c2698200af525b07de84ae9cda92b42d3c83fb3` is compared with its #973 parent `f5ca78a2c6180f47552ac0564874a3a09f3604e7`. Both use Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. The shape worker still handles the six outputs in its existing serial order. YIN stops when it has evaluated the right neighbour of the first qualifying dip. If no dip qualifies, it evaluates the full lag range and applies the same deepest-dip and tie rules. [Stacked draft](https://github.com/tolgraven/tolglow/pull/1017)

## Output equivalence

OpenJDK 21.0.13 passed 47 focused JVM tests and 664 assertions across shape extraction, the capture manager, LFO state and the real Studio QA workers. Definition spacing passed on both changed files. Every one of 396 complete extraction maps matched the original full search across three fixtures, three tempos and eleven clock offsets. The results included 301 shaped, 57 low-confidence, and 38 silent extractions. Nine additional signals covered silence, near silence, discordant audio, unstructured noise, insufficient samples, the first complete YIN tail and frequency endpoints.

The paired direct search matched all 2,400 seeded input and lag-range cases exactly. These produced 602 first-qualifying estimates, 689 deepest-dip fallbacks, and 1,109 absent estimates. The full-band noise benchmark's YIN aperiodicity was 0.9202, which exercises the complete fallback search. [Tests and raw output](linux-run.log)

## Isolated worker batch comparison

Both implementations alternated in one production shape worker. The capture bank first generated four sets of the existing six mixed-band jobs for each tempo. Each arm ran 24 warmup and 64 measured batches on the same thread. OpenJDK 21.0.13 used two effective processors and a 1 GiB heap maximum on a shared Linux executor with a four-CPU quota. The host reported 1-minute load of 1.43 before the run and 1.73 afterward.

Worker CPU measures only `finish-job`. Batch wall time begins just before submit and ends at the last job's publication timestamp. This isolates the worker and its queue while the prepared jobs wait upstream. Capture-thread CPU has its own acceptance check. [Raw distributions](linux-run.log)

| BPM | Full-band worker CPU p50 (ms) | All six jobs' worker CPU p50 (ms) | Last publication p95 (ms) | Last publication p99 (ms) |
| --- | ---: | ---: | ---: | ---: |
| 70 | 4.003 → 1.568 | 4.631 → 2.173 | 6.236 → 3.448 | 7.764 → 5.134 |
| 180 | 4.043 → 1.616 | 4.788 → 2.343 | 6.808 → 3.578 | 16.323 → 5.886 |

In the dedicated full fallback arm, worker CPU p50 was 4.081 → 4.255 ms and p95 was 5.702 → 5.509 ms. The candidate improves the common qualifying path. The earlier M4 receipt used the #973 parent and kept the 5.8 ms hardware publication gate open. [M4 receipt](https://github.com/tolgraven/tolglow/issues/912#issuecomment-7362500179)

## Stock paced Linux comparison

The stock capture-budget pacing fed 48 kHz delayed-synth audio in 480-frame blocks, using the same six LFOs and the production worker. Each measured cell contained 24 publications, with matching per-LFO statuses on both revisions. Nearest-rank p99 is the maximum at this sample count. The host's 1-minute load was 4.15 before and 4.83 after this separate run.

| BPM | #973 publication maximum (ms) | Candidate publication maximum (ms) |
| --- | ---: | ---: |
| 70 | 23.122 | 39.631 |
| 180 | 47.961 | 19.799 |

Both candidates exceeded 5.8 ms in the paced Linux run. The two tempos moved in opposite directions, so the isolated CPU gain does not establish a paced latency gain. Check the same pinned pair in the M4 publication workload before changing the hardware acceptance status. [Raw paced receipt](paced-linux-run.edn)

## Reproduce

From the exact candidate checkout with its parent and the paired Afterglow checkout available, run the focused verification and the stock paced benchmark separately.

```bash
export TOLGLOW_ROOT="$PWD"
export AFTERGLOW_ROOT=/path/to/paired/afterglow
export LEIN_CLASSPATH="$(lein classpath)"
bash /path/to/this/artifact/run.sh verify
bash /path/to/this/artifact/run.sh paced
```
