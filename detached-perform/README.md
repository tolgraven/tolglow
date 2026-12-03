# Detached Perform with a hidden opener

The original viewport follow-up at `2b2e1148` withdrew the capture status query as soon as the opener went hidden. A save in the visible popup succeeded on the host and stayed at Ready to save until the opener returned. [Baseline Chromium receipt](baseline-browser-report.json)

The follow-up uses the real detached Perform UI over the opener’s shared state socket. The fixture simulates only the two documents’ visibility inputs because headless Chromium reports both windows visible. It measures ordinary pad commands, server receipts, the recordings list and the outgoing socket query sets. The show uses a synthetic cue and an in-memory DMX sink. [Follow-up Chromium receipt](browser-report.json)

## Reproduction

Use the revisions in the build receipt as sibling checkouts. From Tolglow with Java 21, Leiningen 2.13.1, Chromium 156 and Node, run `npm ci`, `npm run studio:test` and `npm run studio:build`. Run `bash /path/to/evidence/detached-perform/repro/run-loopback.sh 18685 /path/to/new-control-directory /path/to/output` from Tolglow. Use a fresh controls directory. `CHROMIUM_PATH` overrides `/usr/bin/chromium`.
