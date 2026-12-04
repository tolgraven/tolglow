# Tolglow #1189 current integration

The tested Tolglow tree is `07bad6bbf8278847513b0f282f4fe68b2d1b08e3`, paired with Afterglow `84335e5c9fc19413896fb8ba0b2ec79a3e53338b`. Tolglow's exact owner clock comes from #1192. The application was checked out in temporary storage. [Source revisions](source.txt)

## Owner results

Five JVM suites passed 83 tests and 15,664 assertions on OpenJDK 21. The test-only replay against the branch before the two fixes reproduced 19 failures across 14 tests and 305 assertions.

- In 7/8, the owner remembers the limit of a bar that received no writes and one that refused a write at zero allowance. An edit made after a phase correction to the preceding bar applies when a new bar is entered.
- At 20 BPM in a meter of one-third of a quarter note per bar, the scheduled event sees the same published bar line as the quota. A decimal meter of 2.1 beats per bar produces beat 6.3 for the explicit position, one-bar grid, three-bar grid and one-phrase grid, with adjacent representable samples on either side.
- A direct or scheduled equal-value agent write that would stop an active linked fade spends an allowance. An exhausted write leaves the fade running through dimmer byte 204. An admitted agent interruption and a performer interruption each leave the current dimmer value in place.
- A separate 38-assertion capture verified 3/4 and 7/8 when tempo changes from 120 to 80 BPM. It confirmed the old bar's refusal at the previous tick, the exact bar-line set and a refusal identifying the new bar immediately after it.

[Focused run](owner-focus.log) · [Test-only baseline](red-final-owner.log) · [Exact-clock probe](exact-retarget-boundary.clj) · [Exact-clock result](boundary.log)

## Studio replay

The optimized Studio and compute worker built with zero warnings. Chromium 156 exercised Perform → Live on a 1440 × 900 desktop viewport and a 390 × 844 touch viewport. The replay used a fixtureless runtime, a synthetic logical clock and an in-memory output sink.

The phone's request to change the configured limit from 2 to 7 was held in transit while the desktop saved 1. The stale write returned HTTP 422 with the newer value 1. The phone showed the conflict and restored 1 through **Use configured limit**. A REPL change to 3 was reflected in both viewports. The phone then saved 4, while the playing bar retained 1. Each of two agent sessions appeared with one refusal.

[Optimized build](studio-build.log) · [Browser receipt and asset hashes](browser-report.json) · [Desktop](agent-retarget-desktop.png) · [Phone](agent-retarget-phone.png)

### Reproduce

Set `AFTERGLOW_ROOT` to the paired checkout. From the Tolglow checkout, run `lein test tolglow.agent-retarget-rate-test tolglow.beat-scheduler-test tolglow.lighting-budget-bound-test tolglow.ramp-handover-test tolglow.typed-layers-host-test`. Run `lein check-definition-spacing` in the same checkout.

Install the locked JavaScript packages with `npm ci` and run `npm run studio:build`. Export `TOLGLOW_JVM_CLASSPATH` from `lein classpath` and set `CHROMIUM_PATH` to the Chromium executable. Copy `verify-browser.mjs` into the Tolglow checkout so it can resolve the installed packages. Run `node verify-browser.mjs OUTPUT_DIRECTORY /path/to/capture-owner.clj TEMP_DIRECTORY`. The replay starts and closes its own loopback host.

For the clock-boundary probe, run `java -Djava.awt.headless=true -cp "$TOLGLOW_JVM_CLASSPATH" clojure.main /path/to/exact-retarget-boundary.clj` from the checkout.
