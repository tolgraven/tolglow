# Saved live cue replay at changed tempos

The probe drives an ordinary live cue launch from a show runtime starting at 5,000 ms. It records nine kick features while the clock moves from 120 to 150 BPM, ends the selected run, stores the bounded recording, and reads it back by ID after exporting and restoring the full show. The preserved attachment is `saved-grid.1`, instance `0:1`. The recording keeps both original tempo segments, exactly the nine supplied rows, and track hash `sha256:8881109d7e98e743e93f824561a20346dbc23a018f1aca5b8747ba610d377040`. A later feed after the cue ends stays outside the saved recording.

The target rehearsal changes its clock from 124 to 180 to 70 BPM and makes two stops. The capture checks each output frame against the original swung attacks and the grid's held levels. The captured report includes the 900 DMX packet hashes and the selected 1/12-note grid. The in-memory and restored recordings produced identical hashes on every frame. All four attacks landed within 0.00534 beat of their original positions. The two stops held one lit packet each for 18 and 24 frames. [Prospective receipt](prospective.log) · [Capture report](capture.edn)

The exact master also saved and restored the recording and applied both tempo changes and stops. It reported no grid, played no kick attacks and held dark packets. The four expected replay assertions failed. [Master receipt](master-receipt.log)

## Reproduction

Use OpenJDK 21, Leiningen, and CI-pinned Afterglow `baf6c3687ebb41400236971a99435c530fb2a937`. The source inputs are listed in [pins.txt](pins.txt). Archive master into one scratch directory and the `git merge-tree --write-tree <master> <grid>` tree into another. From each source directory, run `lein -o run -m clojure.main /path/to/probe.clj /path/to/output-directory` with `AFTERGLOW_ROOT` pointing to the pinned companion checkout. The probe writes its synthetic offline show backup and replay report to the output directory.

The same probe passed all 24 assertions again after master advanced to `b38656bd`, which includes the updated save projection from #1082. The merge tree with the same #1067 head is `04f46dc5`. Its capture report matched the first prospective report byte for byte with SHA-256 `7afc8c3ffaf09067f1ea75d0a4ee37da92f55b61d8d3b353505e6346d70ccc0b`. [Latest prospective receipt](latest-prospective.log)
