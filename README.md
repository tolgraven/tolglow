# Studio cue recording follow-up

This verification used Tolglow `59bcd1a227581aebf9a401d6589f19149edbd175`, tree `4b4adc38a7067c8a485f57afd815cc959c7ad2d3`, and CI-pinned Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`.

The Java 21 tests exercised the ordinary Studio Ring launch route. Both stale requests were refused, including the one with the matching arm token. The same token worked on the next launch with the current epoch and a fresh command ID. The shutdown tests checked watcher release and a completed run whose final committed model still awaited the background observer. After shutdown, the REPL recorder could finish and resolve that run's take.

Optimized Chromium used the repository's synthetic Ember cue and an in-memory DMX sink. The already-open inspector read the recording list exactly once after Save. A second window with an expanded inspector inside a collapsed panel made zero reads while collapsed and read the updated list once on reopening. The browser also checked the selected run, release tail, queued cancellation, restore, query lease disposal and both narrow viewports. [Raw browser receipt](browser-report.json)

[Workflow GIF](studio-signal-flow.gif) · [Saved desktop](saved-desktop.png) · [Second window after reopening](reopened-desktop.png) · [Saved phone](saved-phone.png) · [JVM results](focused-lein.edn) · [Studio tests and release](studio-build.txt)

## Reproduction

Use the two pinned source checkouts as siblings. From Tolglow with Java 21, Leiningen 2.13.1, Chromium 156 and Node, run `npm ci`, `npm run studio:test` and `npm run studio:build`. Run `bash /path/to/evidence/repro/run-loopback.sh 18685 /path/to/new-control-directory /path/to/output`. The script starts a capture-only show with the demo patch and drives Chromium. `CHROMIUM_PATH` overrides `/usr/bin/chromium`. Use a fresh control directory each run.

For the focused JVM tests, run `lein classpath /path/to/classpath` and `java -Djava.awt.headless=true -cp "$(cat /path/to/classpath)" clojure.main /path/to/evidence/repro/tol885-review-final-focused.clj` from Tolglow.
