# Push 3 XYZ chooser recovery

See the [final integer-axis and Studio Undo replay](review/README.md) for the follow-up on Tolglow `b294952c`. The original capture and receipts follow below.

The companion branches are based on Afterglow `a1f0a295` and Tolglow `5558fc51`. The recovery revisions are [Afterglow `b7825fc7`](https://github.com/tolgraven/afterglow/commit/b7825fc714497a15d2f2cacdbc39cd92da062845) and [Tolglow `c66860a9`](https://github.com/tolgraven/tolglow/commit/c66860a9553cc91b1f92de21be864fd4ae596caf). The original two-commit draft is [Afterglow #150](https://github.com/tolgraven/afterglow/pull/150).

The captured encoder owns the XYZ draft until lift. A pad can choose X and Y once its frame has been presented. Turning the same encoder edits bounded Z. Lift checks the current cue, parameter schema and committed value, then writes one vector with one operator-history node. Another encoder can keep its own control while the chooser is open. The released beat-ratio chooser uses the same mount and presentation rules.

The Afterglow focused suites cover Push 3, edit history and model commands. The Tolglow variation-control suite replays both aftertouch modes with injected MIDI and a display receipt. It checks that the press before receipt remains consumed, another encoder can edit its own control, Z clamps, XYZ commits once on lift, Undo restores the vector, and a queued external write wins.

Production Chromium 156 rendered four 960 × 160 frames through the Ring display route. The native screen encoder completed 97 header and 97 payload writes to the in-memory USB backend. The early pad press stayed consumed after the first receipt. Lift committed `[7 -6 7]`, Undo restored `[0 1 2]`, and a pad launched Merlot after the closing transfer. The fourth frame shows the return to the cue grid. [Replay receipt](receipt.edn)

![Draft showing X 7, Y −6 and Z 7](03-xyz-draft.png)

![The same cue after lift, with the grid restored](04-grid-return.png)

The production Studio and compute-worker builds each completed with zero warnings. The Chromium run exercised the product source that contains the closing receipt fix. The final Tolglow commit updates only the scheduler-free test fixture.

To rerun the replay, build Studio using `npm run studio:build`, then run `lein classpath` in the Tolglow checkout with the paired Afterglow sources. Use that classpath and the locally installed Playwright module and Chromium.

```sh
export NODE_PATH="$PWD/node_modules"
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main /path/to/capture.clj /existing/capture-directory
```

This exercise covers the XYZ surface in Poly or Mono Aftertouch. Physical controller input and the original color, gradient, and MPE gestures remain separate from this recovery.
