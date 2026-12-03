# External video after checkpoint restore

The optimized Studio bundle opens a retained show checkpoint in the Rig view. A saved file feed appears with **Waiting for connection**. The show keeps its settings, then continues rendering with the input held. **Connect** sends one `activate-source` edit and the captured opener runs once. The capture fixture draws a generated grid at the input boundary. It uses a loopback listener and runs without a Syphon helper or physical lighting sink.

[Before Connect](saved-video-awaits-connection.png) · [After Connect](saved-video-connected.png) · [Browser receipt](video-receipt.json)

Use the Tolglow and Afterglow revisions in the receipt. Build Studio with `npm ci` and `AFTERGLOW_ROOT=/path/to/afterglow npm run studio:build`. The replay runner uses Java 21, Leiningen and Chromium, and accepts the two checkouts and an output directory. [Replay runner](run.sh) · [Loopback fixture](video-owner.clj) · [Chromium assertions](video-browser.cjs)
