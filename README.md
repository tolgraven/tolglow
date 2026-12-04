# Audio LFO draft browser capture

The screenshots show the production Connections editor served by Tolglow `4fac79d7cdf179d9533936b5caf9461c285b9f0b` with Afterglow `36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924`. Chromium verified the served JavaScript against the exact release bundle before opening the editor. The show and inputs are synthetic. Ring runs on loopback with a preview capture sink.

The harness simulates a connection loss, holds an HTTP response to demonstrate projection arriving first, and holds WebSocket projection delivery to demonstrate acknowledgement arriving first. The owner runs the ordinary command path. The refusal capture uses a deliberately invalid band passed through the same owner validation. Labels in the stills and GIF identify the injected conditions.

The numbered PNGs are the original browser captures. The two assembled stills and the GIF add labels outside the captured cards. `capture.json` records the displayed settings, pending state, enabled state, and release-bundle hash. [Draft and independent review](https://github.com/tolgraven/tolglow/pull/1154)

The capture uses the archived release assets in the pinned Tolglow checkout. With the project's Playwright dependencies installed, the preview host runs `host.clj` with a fresh `CONTROL` directory. `capture-browser.mjs` uses that directory and writes screenshots to `CAPTURE_OUTPUT`. [Original replay and source recordings](https://github.com/tolgraven/tolglow/issues/1145)
