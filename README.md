# Studio selected-run signal recording

This verification used Tolglow `74dad1b9a3fb99fa7a7d590caba95cb85c979c52`, a clean merge of archived draft `0f820ce03112f8ed1d56393cf2cd31025bf5f527` and master `4d39a24905ad297355bfadc2d85141963ec79e73`. The paired CI Afterglow revision was `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`.

The optimized Chromium run used the repository’s demo show and an in-memory DMX sink. The first window armed Ember, launched Sage without consuming the arm, and started capture using the ordinary Ember pad. Two windows saw the save to `studio-signal-proof.2`. The bundle held three routed RMS rows and three parameter moves with zero recording frames dropped. The inspector displayed the saved control track. The same browser run verified queued cancellation, stale-epoch refusal, restore clearing the old capture in both windows, and lease disposal on navigation. No status GETs occurred. Phone and tablet layouts fit without horizontal scrolling.

The exact Java 21 focused run passed 12 tests and 168 assertions. It covered a real Ring-selected capture, zero-subscriber lifecycle cleanup, state-stream leases, and the shared raw-track rehearsal path that loads a saved ordinary run from a backup and reproduces the captured DMX digests. The 749 Studio tests passed 5,840 assertions. Both release bundles built without warnings, and the served JavaScript matched the local bytes.

[Workflow GIF](studio-signal-flow.gif) · [Saved desktop](saved-desktop.png) · [Saved phone](saved-phone.png) · [Browser receipt](browser-report.json) · [Capture receipt](capture-receipt.json)

## Reproduction

Use the two pinned source checkouts as sibling directories. With Java 21, Leiningen 2.13.1, Chromium 156, Node and the usual build dependencies installed, run `npm ci`, `npm run studio:test` and `npm run studio:build` from Tolglow. `bash /path/to/evidence/repro/run-loopback.sh 18685 /path/to/new-control-directory /path/to/output` starts the capture-only host and runs the browser workflow. `CHROMIUM_PATH` overrides the default `/usr/bin/chromium`. Use a fresh control directory per run. For the JVM probes run `lein classpath /path/to/classpath` and `java -Djava.awt.headless=true -cp "$(cat /path/to/classpath)" clojure.main /path/to/evidence/repro/tol885-current-focused.clj` from Tolglow.
