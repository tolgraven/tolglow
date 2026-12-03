# Push operator history navigation

This capture uses Tolglow `a1b514e520cb28a2c499ad6a2338c01003e9b0ba` and the CI-pinned Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`. Push 2 uses the established native Undo CC. Push 3 uses the explicit User Mode layout from the paired staging tests. The MIDI and lighting transports only collect output. [Push 2 native control table](https://github.com/tolgraven/afterglow/blob/7cb560a92686aab8e034f15b3aa77c69efe76ddf/src/afterglow/controllers/ableton_push_2.clj#L323) · [Issue #510](https://github.com/tolgraven/tolglow/issues/510)

Both device replays launch a running cue, commit an encoder turn, and travel backward and forward using the default buttons. After a different edit from the previous step, Shift + Undo presents “Choose a redo branch in Studio.” The button lights and later clears without sending a branch-change command. A trusted Studio Apply selects the original alternate. The receipt includes MIDI bytes, history cursor and position, show-owner acknowledgements, and the actual captured DMX dimmer bytes.

Both captures produced the same dimmer sequence, `64 → 96 → 64 → 96 → 64 → 128 → 64 → 64 → 96`. Both emitted the Undo light packets `[176, 119, 127]` and `[176, 119, 0]`. The six-namespace regression run passed all 55 tests and 1,257 assertions. [Packet and owner receipt](receipt.json) · [Push display still](push-2-redo-fork.png)

## Replay

Run `capture.clj` from the exact Tolglow checkout with `test` on the Clojure classpath, the paired Afterglow checkout as `AFTERGLOW_ROOT`, and an absolute artifact directory in `TOLGLOW_PUSH_HISTORY_ARTIFACT`. Set `TOLGLOW_PUSH_HISTORY_HEAD` and `TOLGLOW_PUSH_HISTORY_COMPANION` to the verified source revisions. The probe uses Tolglow’s test transport to feed actual MIDI bytes and tick the real owner. The still is rendered from the captured Push 2 view with the runtime’s AWT renderer.
