# Squared-difference loop on the serial audio LFO worker

The production worker drains pending shape jobs in LFO ID order. A closing bar in the six-LFO QA workload supplies `:bass`, `:bass-fine`, `:full`, `:low-mid`, `:mid` and `:sub`. Naut’s integrated guard run measured 8.725–11.101 ms of wait behind preceding jobs for the last result. The same traces measured 0.132–0.187 ms to enter the first job. #1017 stops the coarse YIN search early when possible. Every lag it evaluates still calls the squared-difference loop, and the full-rate refinement calls the same routine. [Naut timing on #973](https://github.com/tolgraven/tolglow/pull/973#issuecomment-7380362586) · [Naut timing on #1017](https://github.com/tolgraven/tolglow/pull/1017#issuecomment-7366692407)

The scratch patch uses unchecked long index arithmetic inside that loop. Both callers already bound the indexes by the sample array. The compiled bytecode replaces checked `Numbers.minus` and `Numbers.inc` calls with JVM `LSUB` and `LADD` instructions. Both array reads and each ordered floating-point subtraction, multiplication and addition remain bytecode-equivalent. Pending work, sample ownership and callback order use the same worker in both variants.

The original refinement idea is archived for comparison. Clojure 1.12.7’s variadic `min-key` already retains the winning score. Its first two candidates use `<` and subsequent candidates use `<=`. The rejected variant changed selection in a direct NaN case, so the kernel patch leaves refinement logic and comparison semantics alone.

## Source and replay

- Tolglow master `25f752842c50ed2ac5c1794e92bf3992fdaefb03`.
- Stacked reference with guard `2950ad24ec00780a8f7cff36057b080910c923a8`, the [generation integration](https://github.com/tolgraven/tolglow/tree/1bdfcaf73352b9701e4b407e86bc42d33ef9e4e1), and the unchanged #1017 YIN hunk from `8c2698200af525b07de84ae9cda92b42d3c83fb3`.
- Afterglow’s `time.clj` at master’s CI pin `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`, byte-identical to the Naut #973 pin `baf6c3687ebb41400236971a99435c530fb2a937`.
- Java 21.0.13 and Clojure 1.12.7 on shared Linux, two JVM-visible processors and a 768 MiB heap for the replay.

Set `TOLGLOW_ROOT` and `AFTERGLOW_ROOT` to existing clones and `LEIN_JARS` to Clojure 1.12.7 and the two spec jars from the paired classpath. Run the following in a fresh copy. The runner extracts only referenced Git files and deletes the temporary source tree on completion.

```bash
bash bytecode.sh
bash run.sh master:direct guard:direct
bash run.sh master:order guard:order
flock /tmp/tolglow-dec03-owner-tests.lock bash run.sh master:verify guard:verify
```

The direct tests compare raw double bits for 4,007 calls to the kernel and 2,406 calls to the refinement in each source context. The fixture lane compares complete extraction maps, including double bit patterns. The worker lane also compares job metadata and callback order against the original worker.

The guard verify run includes two worker CPU repeats in one JVM. Each repeat runs 192 matched pairs per tempo after 64 warmups per arm, alternating reference-first and candidate-first. It uses the worker’s thread CPU counter around each finish call on already-prepared jobs. The recorded CPU excludes source pacing, worker dispatch, the callback and the later show frame. The 5.8 ms paced publication target still requires the Naut harness.

## Linux results

Each context matched 1,188 complete extraction maps across 99 passage, tempo and offset cells. Each tempo delivered all 24 worker results in the original callback order, with identical metadata and double bits. The master shape suite passed 12 tests and 96 assertions per arm. The guard-plus-YIN suite passed 13 tests and 170 assertions per arm. The raw output retains the separate pass/fail counts and every measured CPU pair.

| Tempo | Repeat | Reference batch CPU p50 | Candidate batch CPU p50 | Paired median saving | Candidate faster |
| --- | ---: | ---: | ---: | ---: | ---: |
| 70 BPM | 1 | 2.278 ms | 1.733 ms | 0.507 ms | 182/192 |
| 70 BPM | 2 | 2.216 ms | 1.761 ms | 0.480 ms | 181/192 |
| 180 BPM | 1 | 2.165 ms | 1.654 ms | 0.495 ms | 182/192 |
| 180 BPM | 2 | 2.184 ms | 1.655 ms | 0.493 ms | 183/192 |

Full-band finish CPU p50 fell from 1.564–1.595 ms to 1.166–1.196 ms across the four cells. The largest share of the six-job saving occurred in that job, which precedes the final three callbacks on the serial worker. The production patch applies on master `2b0dbd45d3a52b8569ad0d9e6fb746122eb3946c`. The shape source, worker, fixture, focused test and CI dependency pin match the earlier recorded master.

## Paced and capture CPU comparison

The paced runner uses the original stock #912 QA function from the archived `6901c080` harness. It tests the generation-preserving guard with the #1017 YIN scan against the same source with the candidate applied. This is the headless 48 kHz generated signal and existing 480-frame capture and worker workload. Both arms and schedules use the same dependencies and worker.

Set `LEIN_JARS` to the complete paired Leiningen classpath’s jar entries. Under the normal host wrapper, run these in separate invocations and retain all lines, including warmups.

```bash
bash pace.sh paced > paced.edn
bash pace.sh capture > capture.edn
```

The paced runner performs both arm orders at 70 and 180 BPM and checks four windows per each of six LFOs in each measured cell. The CPU runner records two 4,500-block capture-thread repetitions per arm and tempo. The #912 limits are 5.8 ms maximum handoff-to-ready and 2 ms capture CPU p99.9. Handoff-to-ready ends before the show callback. The runners open no audio or lighting device.

## Figures from the observed CPU pairs

The still shows the median of summed finish-call CPU for each cell. The animation advances one callback at a time through the observed pair nearest the median saving in the first repeat at each tempo. Both figures are generated from `linux-verification.log` with `python3 render.py` using Matplotlib and Pillow.

- [Worker CPU medians](worker-cpu.png)
- [Worker CPU by callback](worker-order.gif)
