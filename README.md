# Naut controller qualification rehearsal

Tolglow `aa5a61a53a27688632b59ec7fe811310b0605e3e` combines the hardware kit, Push layout recorder and X-Touch display checks on master `053c8103`. Its CI-pinned Afterglow is `dde534b4618eab0747e04ef53177df9b087c9127`. The original three drafts remain independently reviewable. [Combined source](https://github.com/tolgraven/tolglow/tree/aa5a61a53a27688632b59ec7fe811310b0605e3e)

![The Room with Level and Width held](screen/13-room-two-touch.png)

![Holding two scalar controls, opening Tint, and returning to the held Level](room-controls.gif)

The 17 Push images came from the optimized Chromium display using virtual MIDI and an in-memory USB backend. The browser run on `2a753259` received 1,201 complete header and payload pairs. A follow-up commit corrected the operator guide and a console message. The full view and transfer receipts are in [screen/receipt.edn](screen/receipt.edn). Its absolute PNG paths point to the original disposable run. The files here have the same names and digests.

The focused combined suite passed 115 tests and 1,452 assertions. It covers the controller kit, display, authoring variations, Studio state stream and X-Touch host. This rehearsal ran without physical controllers. Earlier Naut hardware receipts are collected on [#693](https://github.com/tolgraven/tolglow/pull/693).

## Capture inputs

![Study of prompt-scoped Push input](push-input.gif)

The two raw samples in [push.edn](push.edn) were recorded after the fixture sent Active Sensing, a legitimate first pad, a stale note between prompts, and the real second pad. The baseline incorrectly learned note 51. The candidate learned note 37. [Replay source](replay.clj) · [Independent prompt-boundary test](naut997-preprompt-gate-review.clj)

![Display failure receipt](xtouch-loss.gif)

The X-Touch fixture answered the firmware query during a text burst, lost the port on the first color write, and failed to reopen for cleanup. Its [EDN receipt](xtouch.edn) preserves all three errors, the completed text measurement and the exact display messages. The separate [CLI fixture](tol1007-rate-failure-final-independent.clj) covers failure before opening, failure during a write and close, and failure in the later cleanup. The diagnostic animations are annotated readings of the synthetic MIDI receipts.

## Reproduction

Use disposable sibling checkouts of the revisions above and set `AFTERGLOW_ROOT` to the Afterglow checkout. From the Tolglow directory, run `lein test tolglow.qa.naut-hardware-test tolglow.qa.naut-display-features-test tolglow.authoring.variation-control-test tolglow.studio.state-stream-test tolglow.surface.x-touch-host-test`. The test fixtures supply virtual devices.

To reproduce the raw input and failure receipts, create an output directory and run `lein trampoline run -m clojure.main /path/to/replay.clj /path/to/output` with the test sources on the classpath. For the screen run, install the pinned npm dependencies, run `npm run studio:build`, then `lein trampoline run -m clojure.main /path/to/capture.clj /path/to/output`. The capture script starts its own loopback host on port 43169, uses Chromium at `/usr/bin/chromium` and supplies an in-memory display transport. The PNGs are the rendered Push framebuffer, 960 × 160.
