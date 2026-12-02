# Device clock review for #980

The original draft [3e5e9ebf](https://github.com/tolgraven/tolglow/commit/3e5e9ebf672797683c4149c441b51694e725200e) applied device clock corrections to capture, waveform and LFO windows. Independent capture experiments and the [Codex review](https://github.com/tolgraven/tolglow/pull/980#discussion_r4775648689) found that the general and stem analyzers still published events on the nominal sample clock. A separate experiment showed that a zero-byte EOF could overwrite the last block’s invalid timing verdict after an arrival clamp. [e104fe62](https://github.com/tolgraven/tolglow/commit/e104fe625f2a28c886ed054c8b6ba6b595131bc5) addresses both findings.

The independent 30-second, 48 kHz run injects a −200 ppm clock and one channel of deterministic kick PCM. The original draft completed at corrected capture time `31006.001200240047 ms`. Its final feature hop ended at `31000.0 ms` and the final kick onset was published at `30500.0 ms`. The EOF experiment reaches the clamp at input block 638 and compares a complete block followed by empty EOF with a final block shortened by one sample.

The independent `tol980-independent-recheck.clj` and matching log use the pushed `e104fe62` sources. The final feature hop end matches the corrected block end, and its 2.0 ms input age matches the injected delivery delay. The final kick onset is within 0.0021 ms of the synthetic device’s true position. Both EOF forms retain invalid timing. The partial block does not complete a fresh feature hop after the clamp, so it has no feature to publish.

`review-regression-baseline.log` runs the two new worker regressions against the three production files from the original draft. It records seven failed assertions. The two drift directions each show about 2 ms of accumulated time error in the feature hop, input age and final stem onset. The exact-multiple EOF stream incorrectly reports valid timing after publishing an invalid last block. `review-regression-corrected.log` records 34 passing tests and 512 assertions in the worker, general analyzer and named-stem suites. The PCM is deterministic. Capture ran through the actual analysis workers and no device was opened.

`review-regression-expanded.log` records 119 passing tests and 1,471 assertions on the same source under OpenJDK 21, covering the configured block sizes, capture, drift, shape worker, direct audio integrations, waveforms and audio LFO in addition to the analyzer suites.

## Reproduce

Use Clojure 1.12.7 and the companion Afterglow pin `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. From the Tolglow checkout at `e104fe62`, point `AFTERGLOW_ROOT` to that companion and run the focused suites.

```sh
lein test tolglow.audio.device-clock-test tolglow.integrations.analysis-test tolglow.audio.stems-test
lein test tolglow.audio.capture-test tolglow.audio.device-clock-test tolglow.audio.drift-test \
  tolglow.audio.shape-test tolglow.audio.stems-test tolglow.integrations.analysis-test \
  tolglow.integrations.audio-test tolglow.waveforms-test tolglow.audio-lfo-test
```

Use the e104fe62 tests with an overlay of the original production sources to reproduce the seven baseline failures.

```sh
baseline=$(mktemp -d)
git archive 3e5e9ebf672797683c4149c441b51694e725200e \
    src/tolglow/audio/capture.clj src/tolglow/audio/stems.clj src/tolglow/integrations/analysis.clj \
  | tar -x -C "$baseline"
java -cp "$baseline/src:$(lein classpath)" clojure.main -e \
  "(require 'tolglow.audio.device-clock-test) (clojure.test/run-tests 'tolglow.audio.device-clock-test) (shutdown-agents)"
```

The two `tol980-review-*` scripts and receipts characterize the original draft. Run either from the original draft checkout with `java -cp "$(lein classpath)" clojure.main path/to/script.clj`. Run `tol980-independent-recheck.clj` the same way from the corrected checkout. `follow-up.patch` is the e104fe62 production/test commit.
