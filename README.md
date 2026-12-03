# Standalone YIN early exit on current master

The preserved #1017 patch applies to Tolglow `b38656bd` as tree `46cb6e13`. Its stable patch ID is `224dbf2d` before and after the transplant. The patch changes only YIN's lag scan and its regression test. The baseline YIN function is identical on current master, the original #1017 parent and the current #973 branch. The candidate uses the released capture clock from #1079 and master’s existing window boundaries. [Preserved optimization](https://github.com/tolgraven/tolglow/pull/1017) · [Device clock recovery](https://github.com/tolgraven/tolglow/pull/1079) · [Separate cycle-tail guard](https://github.com/tolgraven/tolglow/pull/973)

## Exact output

OpenJDK 21 with CI-pinned Afterglow `baf6c368` passed 53 shape extraction, capture, audio-LFO and Studio QA worker tests with 606 assertions. The preserved comparison matched all 396 complete extraction maps across 99 fixture, tempo and clock-offset cells. Both implementations produced 255 shaped, 103 low-confidence and 38 silent results on the tested master. All 2,400 seeded direct YIN comparisons matched, including 689 deepest-dip fallbacks and 1,109 absent estimates.

The supplemental probe matched 25 complete maps across five sample rates, including 22, 27 and 41 Hz in the sub band. It also checked the no-dip and insufficient-input returns, the last tied fallback, and 36 jobs through nine generated 27 Hz releases. For all nine runs, both arms progressed through `:ok`, `:low-confidence`, and two `:silent` windows. [Exact verification log](verification.log)

The Linux isolated full-band worker CPU medians fell from 8.98 to 3.31 ms at 70 BPM and from 8.95 to 3.33 ms at 180 BPM. The full-search noise fallback moved from 9.10 to 8.93 ms. These measurements time prepared batches. The paced publication gate uses the stock capture workload below.

## Naut capture handoff

The published M4 result for the earlier stacked pair improved every measured candidate maximum, with three cells within the 5.8 ms publication limit. The reversed 70 BPM cell reached 5.826542 ms. This standalone tree is ready for a separate experiment on Naut. [Prior M4 receipt](https://github.com/tolgraven/tolglow/pull/1017#issuecomment-7366692407)

Use a free Naut slot with existing device and Room sessions left alone. The helper uses generated 48 kHz PCM and the real shape worker in a headless JVM. It runs in a disposable directory and records the exact source tree, paired revision, host model, Java version and load. The source checkouts supply Git objects. Warm the Leiningen dependency cache before the measurement slot so the runner can use offline classpath resolution.

```bash
shasum -a 256 -c SHA256SUMS
bash run.sh /path/to/tolglow /path/to/afterglow /path/to/receipts verify
bash run.sh /path/to/tolglow /path/to/afterglow /path/to/receipts paced
bash run.sh /path/to/tolglow /path/to/afterglow /path/to/receipts paced-reversed
```

Keep both paced logs and host logs. The forward and reversed modes use the same warmup and reverse the measured execution order. Each measured cell requires 24 publications and matching per-LFO statuses. Compare the candidate maximum at 70 and 180 BPM in both orders with the 5.8 ms limit. The 2 ms capture-thread CPU p99.9 is a separate measurement. The stock helper reports block wall time and publication wall time.

The packaged forward runner completed all four measured Linux cells and matched the output status vectors. At 70 BPM the baseline and candidate publication maxima were 25.94 and 9.05 ms. At 180 BPM they were 16.65 and 8.27 ms. Each cell published 24 results. This validates the runner and records a Linux context for the separate M4 gate. [Linux runner log](linux-paced-smoke.log) · [Linux host receipt](linux-paced-host.log)

Master subsequently advanced to `f0f42226` with the Connections clock readout in #1084. That merge touched Studio readout, CSS, docs and its ClojureScript test. The benchmark remains pinned to the tested JVM tree above.
