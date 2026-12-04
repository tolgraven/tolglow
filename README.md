# Saved track profiles in Studio and the REPL

Tolglow `87e04de73d80b874aff50567db1a6ca19926ed81` ran with its CI-pinned Afterglow `dde534b4618eab0747e04ef53177df9b087c9127` on Linux and Java 21.0.13. The browser ran the optimized Studio bundle produced by `npm run studio:build`, with the asset hash recorded in `release.sha256`.

The host generated a 12,004.625 ms, 8 kHz WAV and used `track-profile/analyze-file` twice with different beat grids. It saved both versions to EDN, removed the WAV, then loaded the two profiles into the preview-only runtime. The two profiles share a recording ID and have distinct analysis IDs.

Chromium selected the revised grid from Studio with the keyboard. The host reported the selected version while still waiting for position. Three controlled trusted observations locked that version. The host reported its reference waveform, and Studio showed its matched sections. A REPL command selected the original grid with both the phone and tablet views open. Both followed the committed selection, including the phone that had an unapplied change to its selection. The desktop Timeline withdrew the previous forecast. After programmatic show restore, a touch operator reapplied the chosen profile for the new epoch, then cleared the selection. See `browser.json` and `browser-host.log`. The touch widths were emulated in Chromium.

The JVM host also verified authorization, request shape, unknown IDs, wrong recording versions, same-selection idempotency, revocation of old publishers and pending events, validity of the new forecast and the new epoch after restore. The focused run passed 47 tests and 764 assertions. The command below runs those JVM suites.

```bash
lein -o test tolglow.studio.section-reference-host-test \
  tolglow.integrations.reference-position-test tolglow.integrations.track-profile-test \
  tolglow.integrations.section-patterns-test tolglow.timeline-test
```

The exact Studio test run passed 782 tests and 6,064 assertions. See `studio-test.log`.

A separate local parity run on the preceding head logged a 500 ms typed-layer fixture-render deadline miss during concurrent builds. The affected namespace passed in isolation on the final head with 3 tests and 12,964 assertions. See `local-parity-timeout.txt` and `typed-layer-recheck.log`.

## Reproduce the browser check

From the exact Tolglow checkout, set `AFTERGLOW_ROOT` to the paired source, install the project dependencies, and build Studio. Set `receipt` to the directory containing this README.

```bash
npm run studio:build
control=$(mktemp -d)
studio_cp=$(lein -o classpath)
java -Djava.awt.headless=true -cp "$PWD/test:$studio_cp" clojure.main \
  "$receipt/browser-host.clj" "$control" &
PLAYWRIGHT_CORE="$PWD/node_modules/playwright-core" \
  node "$receipt/browser.cjs" "$control" "$control"
wait
```

All show runs used preview-only output or disposable capture sinks. The position clock was controlled for this check.

Merged as `156167019a677da27de3e1d1a3f4cfa59aa3e715` after exact-head Studio packaging and pure and parity on Java 17, 21 and 25 passed. [Hosted checks](https://github.com/tolgraven/tolglow/actions/runs/47271704257)
