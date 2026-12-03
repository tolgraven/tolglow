# Perform timeline zoom replay

The six stills show the real Perform panel at a 390 CSS pixel phone viewport. The GIF adds captions to the sampled panels. The center guide stayed within one CSS pixel of the viewport midpoint throughout. The test also reverses direction without lifting, checks ordinary touch and wheel scrolling, and verifies the visible pixels per beat against the selected window.

The release Studio and compute worker were built at Tolglow `2f326ef8610648690cc41557783d94c059347723`. The two subsequent changes affect JVM device validation and show export. The source and release inputs for Studio are identical at `026b0b830fa41ac4c201a6cfbb0c00cea42f485a`. The browser received the recorded release bundle from a loopback show owner at that final revision, paired with Afterglow `baf6c3687ebb41400236971a99435c530fb2a937`.

The test sends Chromium touchscreen and trackpad input, then relative MIDI into each real controller profile through injected ports. The Push 2 session receives its palette handshake first. Push 3 uses an explicit synthetic User Mode layout. Each device receipt records the bytes, the previous selection and the committed owner result. The host uses preview output and captures controller feedback in memory.

To reproduce from the paired checkout, build with `npm run studio:build`. Use an empty control directory and run `lein run -m clojure.main qa-host.clj CONTROL`. The host publishes the loopback port in `CONTROL/ready.json`. Run the adjacent browser script from a module path with the project's `playwright-core` available, passing the loopback origin, an empty evidence directory, and the same control directory. Create `CONTROL/stop` to close the host. The script uses Chromium at `/usr/bin/chromium`.
