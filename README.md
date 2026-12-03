# Recorded kick replay on a beat grid

The fixture feeds nine kick RMS features through the normal show audio callback at 124 BPM, records them with the bounded signal writer, then routes the recorded lane to the chorus wash level through a capture-only rehearsal. It samples 96 output frames per beat at each target tempo and compares complete captured DMX packet vectors.

The original test at `53380b55` reproduced raw replay's timing dependency. It kept the captured input rows, reported no grid, and produced different packet vectors at 70, 124 and 180 BPM. [Original-master receipt](original-master-red.log)

With the beat-grid patch `78711f06`, the selected grid is a 1/12 note, with a pre-offset error of 0.02667 beat. The four recorded swung attacks have a maximum captured output timing error of 0.00583 beat. All 384 captured packets compare equal across the three tempos. The looped take repeated its packet vector, and a transport pause held one output packet across 30 frames. [Capture receipt](capture-grid.log) · [Measured data](capture-grid.json) · [Targeted test receipt](candidate-targeted.log)

The candidate was then rebased with the same patch ID as `26dd70d6` on `a8932656` to include the latest released master. The evidence uses OpenJDK 21 and CI-pinned Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`.

## Reproduction

Run `lein test tolglow.recorded-signal-grid-test tolglow.signal-tracks-test tolglow.rehearsal-test` from the source checkout. Run `lein run -m clojure.main /path/to/capture-grid.clj /path/to/capture-grid.json` to record the measured output. The plotting program reads that report with `python3 /path/to/plot-grid.py /path/to/capture-grid.json /path/to/recorded-kick-grid.png`.

On the published `26dd70d6` head, the captured report matched the earlier report byte for byte. The complete captured DMX digest vectors, attack positions, loop result and pause receipt agree. The targeted 61 tests and 523 assertions and the repository definition-spacing check passed again. [Exact-head suite](release-targeted.log) · [Exact-head capture](grid-release-capture.log)

## Reviewed loop boundary

The independently reviewed `b95b69a3` head replays a pickup recorded at beat 3.98 on a loop from beat 0 to 4. A 1/8-note grid stores its offset as −0.02 beat. The sparse fixture stays dark on the first pass until the pickup, then carries it across the downbeat. Straight playback places it at beat 4.0. A separate fixture confirmed that a nonzero starting value remains available in both modes. The reviewer also exercised live tempo changes, two transport stops and raw version-one playback. [Independent review](https://github.com/tolgraven/tolglow/pull/1067#pullrequestreview-6168471612)

The five focused grid tests passed with 33 assertions. The captured report remained byte-identical to [capture-grid.json](capture-grid.json), with SHA-256 `69dd6456a6a015d41149b8fe0ae8ab18a4616c1a5c072b6cb6c9ade61a6e1ebd`. The broader exact-head run caught a prior-packet hold in plain rehearsal, where the grid and signal playback were disabled. [Focused receipt](reviewed-head-scoped.log) · [Broad receipt](reviewed-head-broad.txt) · [Rehearsal deadline follow-up](https://github.com/tolgraven/tolglow/pull/1050)

To rerun only the grid namespace and capture a fresh report in the same process, use `lein -o run -m clojure.main /path/to/run-scoped-grid.clj /path/to/capture-grid.clj /path/to/capture-grid.json`.

The prospective merge of `b95b69a3` with master `56048ae6` produced tree `66e5ca37`. With the updated Afterglow pin `e2f156be`, its five focused grid tests also passed all 33 assertions. Its independent capture report matched the same JSON byte for byte. [Prospective scoped receipt](prospective-scoped.log)

In the broader prospective run, the legacy raw signal replay case reused the preceding DMX packet at beat 125.25. Its two failed assertions compared the same frame and digest difference. [Prospective broad receipt](prospective-broad.txt)

A local-only control combined master `1e9c9aaa`, recorded-grid head `b95b69a3` and the pending unpaced-rehearsal change `d35c487f` into tree `53180297`. The single overlapping line declares rehearsal options. The control retained both `:signal-grid` and `:worker-timeout-ms`. All 64 tests and 537 assertions passed, covering both previously held-packet cases and the explicit worker path. [Combined control receipt](paired-rehearsal.log)
