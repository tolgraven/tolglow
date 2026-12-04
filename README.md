# Grid lease projection on Tolglow master

The baseline is Tolglow `7c839b8c6d191c2a01847c4265217006ae7638f9` with Afterglow `dde534b4618eab0747e04ef53177df9b087c9127`. The guarded arm overlays the one production file from `5be145e9eaca7a94788a0accbdd113f1d8bdef3e`. The runner applies the original `6937b655a936d87a68fae6bbfd21105e981d4e00` production hunk to a fresh baseline file and verifies byte equality with the overlay.

## Results

All four JVMs produced identical checksums for the seven verification workflows. Each fork supplied 130 ordered DMX frames, with matching public queue snapshots, receipts and launch events. Every timed launch fired at 500 ms in intake order.

| Queued | Mix | Paired median change in owner bytes per pending tick | Paired median change in isolated advance CPU |
| ---: | --- | ---: | ---: |
| 4 | Zero held | −5,357 B | −4.56 µs |
| 4 | Half held | +344 B | −0.29 µs |
| 4 | All held | +332 B | +0.41 µs |
| 64 | Zero held | −117,304 B | −129.34 µs |
| 64 | Half held | +393 B | −7.86 µs |
| 64 | All held | +391 B | −2.67 µs |

At 64 launches with none held, the guard saved 2.13 MiB over the 18 waiting ticks plus dispatch. The dispatch tick alone saved 119.09 KiB. Pending-tick CPU fell in both fork orders for queues with zero held receipts. The isolated advances fell by 6.71 and 2.12 µs at four launches, and by 170.47 and 81.37 µs at 64. The mixed and all-held isolated CPU comparisons changed direction with fork order. So did the 64-launch dispatch and whole post-intake owner CPU comparisons for the zero-held case. Fork-boundary load samples were 4.19–7.48 on Linux x86_64, OpenJDK 21.0.13 and an Intel Xeon Platinum 8573C. The measured CPU costs describe these capture workloads.

[All workload cells and pair medians](results.md) · [Run metadata and raw observations](run.log)

## Workload

- **Owner dwell** measures `show/tick!` for 18 25 ms logical ticks after public `show/submit!` has admitted the launches for beat 1. The show clock runs at 120 BPM. Each burst starts on a fresh eight-fixture demo runtime with a capture sink and serial effects. The first owner tick at 25 ms admits the burst and is excluded from timing.
- **Owner due** measures the public tick at 500 ms, when the full queue dispatches and renders. Every measured and captured burst verifies all receipts fired at 500 ms in intake order and match the committed instance order.
- **Owner post-intake** adds both owner counters within each matched run. The unit is one 19-tick window.
- **Advance dwell** measures batches of 1,200 `cue-timing/advance` calls on an unchanged playing clock and queued model created by `cue-timing/schedule`. The caller uses the returned model and verifies it stays identical. This includes the quantization tick and identifies the change inside the owner cycle.

Four pending launches represent a small interactive queue for this synthetic workload. The stress burst is 64 simultaneous launches. For each size, the workloads have zero, half, or all held receipts. Held launches alternate web and Push sources. Other launches cycle persistent, timed, and one-shot modes. All commands target one fixture each. The timing sink accepts each payload in memory. Separate verification runs retain ordered snapshots, full receipts, cue events, and every DMX universe payload. A separate mixed replay checks the exact lease threshold, two expired web holds before dispatch, a renewed web hold, and isolation when one of two Push gestures releases.

`com.sun.management.ThreadMXBean` samples current-thread CPU and allocated bytes. Each JVM warms up 16 owner bursts per cell plus eight isolated batches per cell, then measures 12 owner bursts and eight isolated batches per cell. The raw CPU column is in nanoseconds. The summary divides both counters by calls or ticks, matches rounds within adjacent forks, and reports medians of those paired differences. The full owner timing includes the in-memory output path. Paired CPU medians vary by run order. The logical clock is unpaced and the sink stays inside the process. The measured demo rig uses inline dispatch, serial CPU rendering, OpenJDK 21 with Serial GC, and fresh JVMs for each arm. The stock mixed-rig 20-burst wall-time acceptance on a quiet Naut host under #918 remains open. [#918 acceptance](https://github.com/tolgraven/tolglow/issues/918) · [Historical Naut comparison for #1015](https://github.com/tolgraven/tolglow/issues/918#issuecomment-7365292390)

## Reproduce

The runner uses the canonical offline Leiningen classpath for the paired source. Set `TOLGLOW_REPO`, `AFTERGLOW_REPO`, `LEIN_BIN`, `GRID_M2`, or `GRID_TMP_ROOT` when the repository or cached dependencies have different local paths. The four default forks run stock, guard, guard, stock. Each logs the loaded source URL, raw thread counters, and semantic capture digests. `summarize.py` checks equality in every fork before printing results.

```sh
set -o pipefail
TOLGLOW_REPO=/path/to/tolglow AFTERGLOW_REPO=/path/to/afterglow ./run.sh 2>&1 | tee run.log
python3 summarize.py fork-*.tsv > results.md
```
