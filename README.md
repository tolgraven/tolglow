# Ableton Live Capture recovery

Studio and the REPL share the Capture command. This production Chromium replay against a simulated Live Set sent a performed lighting phrase and selected its resulting clip. It ran on Linux with a disconnected lighting output. The phone view was emulated at 390 CSS pixels.

![Send the capture and bring its clip into focus](capture-live.gif)

[Desktop panel](capture-desktop.png) · [Phone panel](capture-phone.png) · [Recorded assertions and simulated Set state](report.json)

## Reproduce

Check out Tolglow `023341c0cb8fc107afbc781a01ddc0522052bd22` and Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. Set `AFTERGLOW_ROOT` to the latter. Run from Tolglow with Java 21, Leiningen and the development/test classpath.

1. Run `npm ci` and `npm run studio:build`.
2. Run `lein run -m tolglow.qa.live-capture-studio 19917 target/live-capture-qa`. Wait for the ready message.
3. Run `CHROMIUM_PATH=/path/to/chromium node dev/studio/live-capture-browser-qa.mjs http://127.0.0.1:19917 target/live-capture-qa`. Results appear under `target/live-capture-qa/out`. Create an empty `target/live-capture-qa/stop` file to stop the host.
4. Run `node --test test/js/ableton-live/*.test.js` and `lein test tolglow.integrations.phrase-clip-test tolglow.integrations.live-capture-test` with the paired checkout. The JVM cases exercise same-batch release and retrigger, track ownership, and a lost release across hand-back.

The GIF shows three recorded panel states at reading speed. Run `python render.py` beside the PNGs to regenerate it with Pillow and DejaVu Sans.
