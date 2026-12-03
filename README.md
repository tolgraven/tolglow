# Selected run signals in Studio

This verification used Tolglow `de9e5251802df638f48e70664e10279bd48fc919` on `572ad18f7218dea2245bfde3c4e7518be2b9578c`, OpenJDK 21, the CI-pinned Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf` and Chromium `156.0.8078.79`. The release frontend and compute worker compiled with zero warnings. The loopback server used the existing Studio listener and the scheduled show with an in-memory DMX sink.

The first window chose Ember, selected routed signals and parameter moves, and armed its next launch. Launching Sage left the arm active. The ordinary Ember pad started capture. After the release tail, two windows saw the save to `studio-signal-proof.2`. Studio's per-beat inspector agreed with the REPL inventory, which contained three RMS rows and three parameter moves. The capture dropped zero recording frames. See the report for the packet count and track hashes.

The screenshot sizes were 1280 × 1000, 390 × 844 and 820 × 1180. The phone and tablet checks found no horizontal page or panel scroll. Both observer windows used a websocket lease and issued zero status GETs. A stale-epoch arm was refused. Restoring the starting show cleared both windows’ saved status, and navigating the second window to Connections dropped its lease. Cancelling an ordinary quantized cue surfaced its capture failure in both windows.

The Ring and lifecycle receipt covers 57 assertions on real owners without a web request required to release a rejected or superseded writer, run watch and frame observer.

## Reproduction

Build the Studio release in the source checkout with `npm ci` and `npm run studio:build` using the pinned Afterglow. From the same checkout, start `lein run -m clojure.main /path/to/loopback-show.clj 18685 /path/to/controls`. Wait for the control directory's `ready.json` and run `CHROMIUM_PATH=/path/to/chromium node /path/to/browser.mjs http://127.0.0.1:18685 /path/to/controls /path/to/screens`. Use a fresh control directory per run. The browser script closes the capture host when it finishes. You can also run `bash /path/to/run-loopback.sh 18685 /path/to/controls /path/to/screens` from the source checkout. The wrapper uses `jq` and writes each process exit status to `process-status.txt`.
