# Push encoder touch before stage admission

Tolglow base `60cf62606a5339b6d6739d9fec0b4e6b8fbf828c`, candidate `8a5d197a5b6f343197933c9c259b43c3d6bbbc5c`, and CI-pinned Afterglow `baf6c3687ebb41400236971a99435c530fb2a937`.

The replay drives both Push profiles through their production MIDI translators and show owner. It captures the actual semantic render, MIDI input bytes, owner replies, staged level, and running instance levels. The Push 3 layout is synthetic. No physical input or output was opened.

The virtual operator holds Shift and the cue pad, releases Shift and touches encoder 1 while the owner's Open receipt remains pending. With the encoder still held, the owner admits the stage and the operator turns one detent. The base records no edit, and pad release starts the cue at Level 0.25. The candidate records one Begin and Sample with the same stage ID and sequence, shows 0.375, and launches once at that value. The integrated fixture includes early pad and encoder release, Delete while Open waits, external cancellation before observation, stale snapshots, and removal of the cue while the first touch is waiting.

From a Tolglow checkout at either revision, open the test classpath with the paired Afterglow sources. Run `TOLGLOW_PREOPEN_CAPTURE=/path/to/output java -cp "<test-classpath>" clojure.main capture.clj` after creating the output directory. Run each source into its own output directory before running `python3 render.py /parent/of/base-and-fixed /output` to recreate the comparison.

The three regressions had 20 expected failed assertions on the base, all from the held detent. The candidate passed the seven-namespace integration with 68 tests and 1,367 assertions.
