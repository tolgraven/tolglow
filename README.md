# Audio shape finalization at the first measured bar

The two Naut traces used the integrated tail guard, early-exit YIN and bounded-index difference loop from #973, #1017 and #1120. In the largest batch at each tempo, post-acquisition time exceeded the 5.8 ms handoff budget. At 70 BPM, finish-call CPU alone used 6.243 and 5.844 ms in the first measured bar of the two runs. The same measurement in the second bars fell to 3.164 and 2.949 ms. At 180 BPM, the two late batches combined 5.700 and 5.059 ms of finish CPU with 0.286 and 1.094 ms of elapsed time above that CPU counter inside the finish calls. The elapsed time also includes intervals outside those calls. [Naut source receipt](https://github.com/tolgraven/tolglow/pull/1120#issuecomment-7397953268)

![Naut finish-call CPU by LFO and elapsed readiness for each measured bar](naut-worker-cpu.png)

The capture-only replay generates the original delayed synth fixture and applies the original 480-frame bank step at 48 kHz. It recovers four six-job batches at 70 and 180 BPM. Including warmup, all 60 observed Linux statuses matched the corresponding positions in each original Naut trace. The full-band coarse search evaluates 583 lags and 932,800 squared-difference terms in each of those eight batches. Both bass LFOs evaluate about 44,000 refinement terms apiece in each measured bar. In the two 70 BPM Naut traces, the full-band job used about 2.65 ms of CPU in the first bar and about 1.7 ms in the second. The repeated operation count rules out a longer coarse search in the first bar of this fixture. The source of the additional elapsed time remains open. [Exact per-bar counts](linux-counts.edn)

The staged Linux replay points to the full-band YIN call as the largest item and shows CPU use in cycle-point averaging for multiple LFOs. The first measured 70 BPM batch used 1.166 ms in resampling across four shaped jobs, counting both passes for each job. The stage wrapper adds clocks and records diagnostics in the worker. Use this run for attribution. [Raw Linux stage rows](linux-stages-1.edn)

## Candidate

The isolated change applies to the cycle-point average. It computes the phase fraction once per output point and accumulates interpolated samples through a primitive loop. The loop starts with the first interpolated value, keeping the same floating-point operations and left-to-right sum. The valid caller provides a positive refined period, one through eight periods to average, a provisional or fractional phase offset, and 8–63 points. [Production diff](shape-resampling.patch)

An alternating paired replay on Linux used the same prepared job and sample array for both arms on the original serial worker. It compared the entire extraction maps, raw double bits and job metadata in original callback order. Readiness timestamps were excluded from those comparisons. Each row reports 96 measured pairs after 48 warmup pairs at that tempo. All 4,608 measured callbacks across both runs matched. The fixture matrix matched 1,098 complete extraction maps over 99 passage, tempo and offset cells. A further 160 cycle-point cases matched raw double bits, including signed zero and subnormal inputs. The focused suite passed 13 tests and 170 assertions per arm.

| Run | BPM | Reference batch CPU median | Candidate batch CPU median | Paired median saving | Paired saving on bar 1 inputs |
| --- | ---: | ---: | ---: | ---: | ---: |
| 1 | 70 | 2.082 ms | 1.825 ms | 0.230 ms | 0.241 ms |
| 2 | 70 | 1.941 ms | 1.712 ms | 0.261 ms | 0.203 ms |
| 1 | 180 | 1.793 ms | 1.631 ms | 0.179 ms | 0.135 ms |
| 2 | 180 | 1.658 ms | 1.509 ms | 0.137 ms | 0.160 ms |

The first-bar column represents the exact first measured bar's inputs after alternating warmups. This is a prepared-job CPU comparison on shared Linux with OpenJDK 21.0.13 and two JVM-visible processors. Mac timing and the stock 5.8 ms deadline require the paired Naut run. [Paired run 1](linux-paired-2.edn) · [Paired run 2](linux-paired-repeat.edn) · [Fixture and test output](linux-exact.edn)

## Run

Set `TOLGLOW_ROOT` and `AFTERGLOW_ROOT` to the existing clones and `LEIN_JARS` to the JAR entries from the paired Leiningen classpath. The runner uses an isolated extraction and the same fixed stack as the [Naut stage recipe](https://github.com/tolgraven/tolglow/tree/57d9f5b1633e3e3e62e77249ba163414bca3ce75). The app base is `2b0dbd45d3a52b8569ad0d9e6fb746122eb3946c`, the guard is `2950ad24ec00780a8f7cff36057b080910c923a8`, #1017 is `8c2698200af525b07de84ae9cda92b42d3c83fb3` and the paired Afterglow revision is `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. Both arms apply the generation integration and difference patches from `1298e9a4c31ae19416ea4f7ed0e1f8203dc5baf5` and use the stock `6901c0808131b95a98b830dc3c56980b455f3d16` QA source. The resampling source commit is `5de18e49d66e1063344dcabeb013f8baf028cf62` on #1120 at `2233c5ed1eff43a9c3171c6e731373c757b4e3c5`.

```sh
bash -n run.sh
bash run.sh counts > counts.edn
bash run.sh stages > stages.edn
bash run.sh verify > exact.txt
bash run.sh paired > paired.edn
```

Use the standard sequential Naut wrapper for the next timed capture. Start with the stock uninstrumented pacing and use independent JVMs in the order reference, candidate, candidate, reference. Save every row, including the initial 180 BPM warmup. Each measured cell has 24 results at one tempo. Compare status vectors against the companion trial and check the stock maximum over all 24 jobs.

```sh
bash run.sh paced reference > paced-a1.edn
bash run.sh paced candidate > paced-b1.edn
bash run.sh paced candidate > paced-b2.edn
bash run.sh paced reference > paced-a2.edn
```

If the uninstrumented timing still misses, run `bash run.sh paced-stages reference` and `bash run.sh paced-stages candidate` separately to see per-job CPU in decimation, YIN, refinement, resampling, phase, and normalization. Those diagnostic calls add worker-side clocks. They use the same capture producer and submit loop, and verify every LFO's order and status against QA. Use the stock runs for the deadline check. All input comes from the deterministic fixture, and the QA worker returns its results in memory. The diagnostic runner on Linux passed the 12 warmup and 48 measured callback checks on the candidate. All 60 statuses matched the previously archived Naut reference. The 70 BPM shared-Linux diagnostic maximum was 9.151 ms. [Diagnostic smoke rows](linux-paced-candidate-stages.edn)

The `naut/` files are byte-for-byte copies of the two original traces and summaries published at `c45301bc9572a400318bdd21ec02b60e38e7d9ee`. Regenerate the still with `python3 render.py` and Matplotlib. [Original trace and summaries](https://github.com/tolgraven/tolglow/tree/c45301bc9572a400318bdd21ec02b60e38e7d9ee/audio-worker)
