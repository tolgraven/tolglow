# Scheduled launch forecast in Studio and the REPL

The loopback preview host committed two scheduled agent cue launches for beat 200.5. One targets an explicit head. The other uses a show-wide sweep. The owner receipt accepted both. The REPL and Studio report one supported launch and one unestimated event. The recorded host has no launch calibration, so Studio displays `null` for both calibration and estimated cost. The forecast is a read of the committed queue.

Open **Debug → Agent observation → Read snapshot** and choose `budgets` from **Snapshot section**. `forecast-desktop.png` shows the actual Snapshot pane. `launch-forecast-studio.gif` shows the Studio view before the read, after the snapshot, and after choosing `budgets`. The GIF crops three Chromium captures and replays them at a readable pace.

`schedule-receipt.edn` and `repl-launch-forecast.edn` record the owner acknowledgement and REPL read. `forecast-desktop.json` and `forecast-tablet.json` are the forecast sections extracted from real HTTP responses and compared against the rendered pane. `browser-report.json` records snapshot and delta results in headless Chromium 156.0.8078.79 at desktop, tablet-size and phone-size viewports. The desktop used `compact`, tablet used `full`, and phone used `tick` to check that the smaller profile stays unchanged. The host uses preview output and a disposable credential store.

## Capture provenance

The live backend code was captured after `4f19a912c065` with Afterglow `66dde0b4e195f4138329d03d5c455d1dffe2c59f` and Java 21.0.13. The canonical research fixture was then updated at `82ad9ad07ca6`; that file is outside the running backend and browser. `test-revision.txt` records the complete JVM test revision.

The capture used a retained optimized Studio build from `7a99ee580ced432eafb03388565164bbc4da4695`. The #830 build inputs match it except for the Audio LFO, Connections and Stems panels and three frontend test files. The Debug view, router, observation client and shared assets match, and the browser harness checked the bytes served for both optimized scripts against `studio-assets.sha256`. This qualifies the demonstrated Debug interaction against the candidate backend. It was not a fresh end-to-end frontend rebuild or a physical iPad Safari run.

From a complete paired checkout, the production QA entry point is `npm run studio:build` followed by `lein run -m tolglow.qa.studio-browser agent-observation <output-directory>`.
