# Six simultaneous audio LFOs on the integrated cycle guard

The control is Tolglow master 60cf62606a5339b6d6739d9fec0b4e6b8fbf828c. The candidate adds the extractor from #973 at 2950ad24ec00780a8f7cff36057b080910c923a8 with the generation-preserving integration patch. Both use Afterglow baf6c3687ebb41400236971a99435c530fb2a937. This is a shared x86-64 Linux run using OpenJDK 21.0.13+9, two JVM-visible processors, a 768 MiB heap and synthetic mono PCM at 48 kHz. Each 480-sample block spans 10 ms. Six cycle LFOs on five bands close together. No audio or lighting device is opened.

| Tempo | Source | Capture CPU p99.9, two repetitions (ms) | Max handoff to shape finish, stock paced run (ms) | Shapes received |
|---|---|---:|---:|---:|
| 70 BPM | Master | 3.438 / 5.791 | 12.464 | 24/24 |
| 70 BPM | Guard | 1.792 / 2.058 | 12.601 | 24/24 |
| 180 BPM | Master | 2.497 / 2.564 | 7.076 | 24/24 |
| 180 BPM | Guard | 2.546 / 1.594 | 6.791 | 24/24 |

Each measured capture cell covers 4,500 intervals between consecutive source reads on the capture thread. This includes generating each input block, decode, analysis and handoff. The capture CPU measurement omits work on the separate shape worker. Window delivery was checked independently by the stock paced harness. Its timestamp starts after the extractor bank has closed the window and ends at the worker's completion timestamp, before invoking the show callback. It measures worker delivery readiness. It excludes any further delay until a show frame uses the result.

The uninstrumented paced runs exceeded the requested 5.8 ms shape budget in both implementations. The guard exceeded the 2 ms capture p99.9 in one repeat per tempo. All expected results arrived, including low-confidence analyses. These are shared-executor timings. Physical Mac or audio-device timing remains open.

The separate diagnostic trace accounts for the time a job spends behind the other five jobs. In both guarded runs per tempo the slowest job was the last one serviced (sub-bass). At 70 BPM the two jobs waited 29.31 and 22.65 ms while other jobs were serviced, then spent 1.14 and 0.53 ms on their own calculation. At 180 BPM those pairs were 6.58/0.37 and 7.90/0.19 ms. These are instrumented wall times, including worker scheduling and bookkeeping between jobs. The traced executions yielded identical result subsets across the two repetitions of each arm and tempo. Use the independent stock measurements above for the budget. The delayed-synth pitch regression and retune correctness are covered in the earlier [extractor replay](https://github.com/tolgraven/tolglow/pull/973#issuecomment-7379123049).

## Reproduce

Use Git checkouts containing the source and harness revisions referenced in run.sh. Set TOLGLOW_ROOT and AFTERGLOW_ROOT to those checkouts and LEIN_JARS to the colon-separated dependency jars from the paired project's Leiningen classpath. Run the following in a fresh copy of the receipt directory. Each harness overwrites its corresponding EDN output.

```sh
bash run.sh replay latency shapes
```

The runner extracts the pinned source into temporary storage. The baseline namespaces are renamed to coexist with the guard in one JVM per harness. The original QA functions are taken from Tolglow 6901c0808131b95a98b830dc3c56980b455f3d16. replay.edn records unpaced read-to-read CPU, latency.edn holds the separate instrumented traces, and shapes.edn holds the stock paced runs. All three invocations exited zero. Warmups are included in the raw files and excluded from the table.
