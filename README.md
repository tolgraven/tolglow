# Studio audio LFO edit replay

The show starts with a 3-bar input window and a 4/3-beat morph between distinct waveforms. The operator edits smoothing in Studio while a second operator changes the silence policy from the running REPL. The replay checks the exact stored fraction, both active morph endpoints and the waveform sampled at the same musical position. It then explicitly changes the period and verifies a later REPL edit while the form has another pending change.

To reproduce, check out Tolglow at `ebf9204e8b60953adf034731d29422ac85c51aea` beside Afterglow at `36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924`. From Tolglow, install the locked npm dependencies and run `npm run studio:build` and `npm run studio:test`. Copy this branch’s browser.mjs into the Tolglow checkout so Node resolves the project's Playwright package.

Set CONTROL and RECEIPT to fresh temporary directories in both shells. Run `java -cp "$(lein classpath)" clojure.main /path/to/host.clj` and `node browser.mjs` from Tolglow. The browser script defaults to /usr/bin/chromium. The synthetic show uses a loopback server and a capture sink. The browser closes the host through its temporary control directory.

The JSON contains the owner readbacks and outgoing Studio command bodies. The checksums identify the release assets under test.
