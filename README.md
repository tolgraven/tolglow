# Perform signal recording outside the viewport

The optimized Studio browser check scrolls the collapsed recording panel out of view, then replaces its arm through the shared JVM session API. The ordinary Ember pad sends the replacement token and records the cue. A second Studio window keeps its expanded inspector offscreen while saving from the first window. The check compares HTTP list reads and waits for the saved take after scrolling back.

The original build at `59bcd1a2` issued one list request from the offscreen window. The follow-up expects zero until the window scrolls back. Both windows use the state stream for launch and capture status. The loopback show sends DMX to an in-memory sink. [Baseline browser report](baseline-browser-report.json) · [Follow-up browser report](browser-report.json)

## Reproduction

Use the Tolglow and Afterglow revisions in the build receipt as sibling checkouts. From Tolglow with Java 21, Leiningen 2.13.1, Chromium 156 and Node, run `npm ci`, `npm run studio:test` and `npm run studio:build`. Run `bash /path/to/evidence/repro/run-loopback.sh 18685 /path/to/new-control-directory /path/to/output` from the Tolglow checkout. Use a fresh controls directory. `CHROMIUM_PATH` overrides `/usr/bin/chromium`. Set `TOL1055_OFFSCREEN_READS=1` to record the original behavior.
