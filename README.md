# Ableton Live Capture recovery

Studio and the REPL share the Capture command. In production Chromium on Linux, the open Connections panel followed REPL setup and send over the Studio state socket. The send enabled **Open clip in Live** and made the MIDI clip available for download. The replay also sent and focused a clip from Studio and observed a changed playback binding and dropped event without reopening the page. It used a simulated Live Set and in-memory lighting output. The phone view was emulated at 390 CSS pixels.

![Send the capture and bring its clip into focus](capture-live.gif)

[Capture after REPL send](capture-after-repl-send.png) · [Desktop panel](capture-desktop.png) · [Phone panel](capture-phone.png) · [Recorded assertions and simulated Set state](report.json) · [Build inputs and asset hashes](build-inputs.txt) · [Capture clock before and after replay](capture-clock.json)

The replay served the exact Tolglow checkout below with optimized Studio assets built at `3080bab24b8469b3ae3f749f9fbdcac19d3e3a88`. The Studio release inputs are identical at both commits. The Studio suite passed 668 tests and 5,240 assertions.

## Reproduce

Check out Tolglow `9db9b5b7ca54f7a13bcb0ca2a2464f9b4cae56d9` and Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. Set `AFTERGLOW_ROOT` to the latter. Run from Tolglow with Java 21, Leiningen and the development/test classpath.

1. Run `npm ci` and `npm run studio:build`.
2. Run `lein run -m tolglow.qa.live-capture-studio 19917 target/live-capture-qa`. Wait for the ready message.
3. Run `CHROMIUM_PATH=/path/to/chromium node dev/studio/live-capture-browser-qa.mjs http://127.0.0.1:19917 target/live-capture-qa`. Results appear under `target/live-capture-qa/out`. Create an empty `target/live-capture-qa/stop` file to stop the host.
4. Run `npm run studio:test`, `node --test test/js/ableton-live/*.test.js` and `lein test tolglow.integrations.phrase-clip-test tolglow.integrations.live-capture-test` with the paired checkout. The JVM cases exercise same-batch release and retrigger, track ownership, and a lost release across hand-back.

The fixture stops the transport after recording two cues, so the phrase remains in the capture window while Chromium starts. The GIF shows four recorded panel states at reading speed. Run `python render.py` beside the PNGs to regenerate it with Pillow and DejaVu Sans.
