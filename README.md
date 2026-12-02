# Six audio LFOs at 70 and 180 BPM

This is an exploratory release-JVM comparison for Tolglow #912 and #973 on a shared Linux executor. Six cycle-mode analysers read the same 48 kHz delayed-synth passage in 480-sample blocks. Two use the same band. The companion, physical inputs and output drivers are disconnected. Independent Java and browser tests shared the executor's four-CPU quota during measurement.

The baseline is `5558fc51beb82393f485ecb405d52826e2298025`. The guard is `f5ca78a2c6180f47552ac0564874a3a09f3604e7`. Both use Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. The original measurement functions come from Claude's archive `6901c0808131b95a98b830dc3c56980b455f3d16`. Each comparison uses OpenJDK 21.0.13, two visible JVM processors and a 768 MiB maximum heap. Both versions run in one JVM per experiment. Only namespace names in the baseline capture, analyser and shape-worker sources are rewritten, so both copies can coexist.

- `paired.log` measures capture-thread CPU and elapsed time from one source read to the next with the archived harness. This includes synthesis of the input block. Each measured cell covers 4,500 blocks. The first two lines warm the implementations.
- `stages.log` measures the capture thread after returning the input block until just before its next read. It measures input synthesis separately and marks blocks that submitted shape jobs. The 70 BPM cells had 13 closing blocks each. The 180 BPM cells had 33. The worker's own CPU is outside these measurements.
- `shapes.log` measures elapsed time between preparing each batch for handoff and the worker finishing a shape. It uses the original paced QA fixture. Each five-bar cell requires four complete windows and 24 results. The two three-bar warmups are excluded.

The test measures no end-to-end audio-interface latency. A quiet host is needed to establish a device-specific release budget. A passing audio confidence test and a passing timing budget have separate criteria.

## Replay

The Tolglow Git checkout must contain all three Tolglow revisions above. Use the paired Afterglow source on its Leiningen classpath. With that checkout available:

```sh
export TOLGLOW_ROOT="$PWD"
export LEIN_CLASSPATH="$(lein classpath)"
bash /path/to/run.sh replay
bash /path/to/run.sh stages
bash /path/to/run.sh shapes
```

## Measured results

Each capture value is the 99.9th percentile of thread CPU time in milliseconds. The two values are separate runs. The final column is the slowest of the 24 shape results in the paced run, measured in elapsed milliseconds.

| Tempo | Revision | Source read to next read | After read to next read | Maximum shape delay |
|---:|---|---:|---:|---:|
| 70 | baseline | 16.77, 17.35 | 31.84, 5.83 | 25.64 |
| 70 | guard | 3.85, 3.28 | 76.22, 50.20 | 16.39 |
| 180 | baseline | 17.48, 46.90 | 15.28, 33.00 | 42.39 |
| 180 | guard | 15.17, 27.50 | 8.10, 29.68 | 12.49 |

Both revisions exceeded the requested 2 ms capture and 5.8 ms shape limits on this host. The ordinary blocks also had slow outliers after excluding input synthesis and the blocks that closed a musical window. All 24 expected shapes were delivered in every measured paced cell. Between-run variation was large. These timings leave the release performance gate open.
