# Six-shape handoff timing for Tolglow #912

The two missed Naut candidate trials were 6.677291 ms at 70 BPM and 7.122542 ms at 180 BPM against 5.8 ms. The producer's maximum closing-block spans were 1.269708 and 1.198000 ms in those cells. Each span starts before the stock handoff and ends after `:submit!` returns, so at least 5.407583 and 5.924542 ms of the corresponding maximum delays occurred after submit returned. The paced report retains only the maximum and status vectors. Capture CPU was measured separately in an unpaced process. [Paced rows](https://github.com/tolgraven/tolglow/blob/210964fc24977d501a359c553c6160d3bf8ae1b7/paced/paced.edn) · [Stock QA source](https://github.com/tolgraven/tolglow/blob/6901c0808131b95a98b830dc3c56980b455f3d16/dev/tolglow/qa/audio_lfo.clj)

This probe determines whether a late result needs pre-acquire time to exceed the deadline. If acquire-to-ready fits 5.8 ms and handoff-to-ready exceeds it, the pre-acquire interval is needed to explain that miss. Subtract the closing-block maximum to bound the share after submit returned. If acquire-to-ready also exceeds the budget, examine cumulative finish CPU, elapsed-minus-CPU inside the finish calls, and time between jobs, against on-time windows from the same tempo. The probe cannot name a scheduler, GC, or process as the cause of elapsed-minus-CPU time.

## Run

Use the same existing Tolglow and Afterglow clones and paired Leiningen JAR classpath as the Naut #1120 run. The launcher pins the guard integration, #1017 YIN change, #1120 candidate, production worker, and stock QA recorder to that recipe. It applies the timing overlay to extracted sources in a temporary directory. [Source recipe](https://github.com/tolgraven/tolglow/tree/1298e9a4c31ae19416ea4f7ed0e1f8203dc5baf5)

```sh
bash -n trace.sh
# Set TOLGLOW_ROOT, AFTERGLOW_ROOT and LEIN_JARS as in the published recipe.
bash trace.sh check
bash trace.sh trace > worker-stages.edn
```

`check` drives the real worker queue with six stub jobs and verifies order and elapsed accounting. It passed locally with OpenJDK and Clojure 1.12.7. Schedule `trace` through the existing Naut wrapper when the host is available. It runs the candidate only, with one warmup and one 24-result observation at each tempo. It uses generated input and opens no devices.

## Read a row

Every row covers the interval from its bar's stock handoff to that shape's original `:finished-ns` readiness stamp. The overlay adds clocks and recording exclusively on the shape worker, leaves `:submit!` and the paced producer loop unchanged, and emits rows after the worker joins. The stock maximum and each per-LFO status vector are checked against the recorded rows.

- `:handoff-to-acquire-ns` includes the stock producer bookkeeping, queue admission, semaphore signaling, and the time until the worker returns from acquisition. `:submit-return-to-acquire-lower-bound-ns` subtracts the largest whole closing-block span in the cell and floors the result at zero.
- `:acquire-to-first-entry-ns` covers draining permits, taking pending jobs, ordering them, and any elapsed time before entering the first finish call.
- `:finish-wall-ns` and `:finish-cpu-ns` sum the finish calls through the current job. Their difference is `:finish-wall-minus-cpu-ns`. Clock resolution, clock-read ordering and probe cost can appear in the difference.
- `:inter-job-wall-ns` sums readiness-to-next-entry gaps through the current job. It includes previous QA callbacks and the probe's own worker-side bookkeeping. `:worker-cpu-through-ready-ns` measures the wider acquire-to-ready span on the same CPU clock.
- The handoff-to-acquire, acquire-to-first-entry, inter-job wall, and finish wall fields sum to the observed handoff-to-ready span.

Use the instrumented rows for attribution and the existing uninstrumented results for acceptance. If every instrumented result is within budget, this trace has no late row to attribute. A later show frame consuming the shape is beyond the readiness stamp. [Uninstrumented Naut results](https://github.com/tolgraven/tolglow/pull/1120#issuecomment-7396390834)
