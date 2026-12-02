# Push 3 XYZ review corrections

These receipts cover [Tolglow `b294952c`](https://github.com/tolgraven/tolglow/commit/b294952c6b642e211a6953acac1520d30414e301) paired with [Afterglow `b7825fc7`](https://github.com/tolgraven/afterglow/commit/b7825fc714497a15d2f2cacdbc39cd92da062845). The correction changes backend projection and XYZ input. The production Studio and display bundles are identical to the bundles used in the [original replay](../README.md).

The previous Tolglow revision marked the edited XYZ vector and its parent unavailable in the Studio history projection. The same revision produced fractions on integer components and threw on nonfinite encoder input. The regression replay exercised the original production namespaces against the paired Afterglow source. [Baseline log](baseline-regressions.log)

The corrected focus passed 36 tests and 730 assertions. The fixtures use real MIDI decoding with injected packets and the Studio state and command handlers. They check that an integer pad maps to the nearest allowed integer, Z uses one or the authored/override step, Shift retains the integer step, ranges clamp at their inclusive integer endpoints, and nonfinite detents leave the draft untouched. Both Poly and Mono Aftertouch preserve the normal Undo route. [Test log](tolglow-focused.log) · [Definition spacing](tolglow-spacing.log)

Chromium 156 rendered the integer XYZ draft through the production display route with in-memory USB writes. An early pad press stayed consumed, another encoder received its own touch and lift, and the pad at \[2, 5\] plus one Z detent produced `[3 2 4]`. The running cue kept `[0 1 2]` until lift. The closing receipt restored the cue grid and a normal pad launched Merlot. [Display and model receipt](receipt.edn)

Chromium then opened the actual Studio History panel and clicked enabled Undo. The request reached the running Studio listener on `POST /api/command`. The show accepted the command, moved its cursor to the parent, and restored `[0 1 2]`. The panel enabled Redo after confirming the result. [Browser request and receipt](studio-http.json)

![Integer XYZ draft on the rendered Push display](01-xyz-integer-draft.png)

![Studio History after the XYZ commit, with Undo enabled](03-studio-undo-enabled.png)

![Studio History after Undo, with Redo enabled](04-studio-undo-restored.png)

The previous Tolglow Java 17 pure job reported one failure over 2,220 tests, at the test of a Studio socket's in-flight retirement. The initial surface query returned stale and late. [Hosted job](https://github.com/tolgraven/tolglow/actions/runs/46957695450/job/143736747438) · [Log excerpt](hosted-java17-failure.txt)

For a repeat, build Studio using `npm run studio:build`, then run with the paired Afterglow and the Tolglow classpath. The capture takes an existing output directory and the companion Studio runner. Chromium at `/usr/bin/chromium` and the project’s Playwright module are required.

```sh
export NODE_PATH="$PWD/node_modules"
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main /path/to/review/capture.clj /existing/capture-directory /path/to/review/studio-history.cjs
```

Physical Push 3 touch, LEDs, and display qualification are pending.
