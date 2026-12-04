# Studio Stems and a concurrent patch change

The release browser uses a synthetic guitar input and a loopback show with a capture sink. The competing-route images show the current patch after the first tab's delayed save reply. The separate owner replay sends the old sequence and the atomic sequence to the same host API and records each resulting graph, enable state and knob value.

Use Tolglow and Afterglow from revisions.txt. Run check-owner-order.clj with clojure.main on the paired project and test classpath.

## Release browser replay

Build the pinned Tolglow checkout with `npm ci` and `npm run studio:build`. Set `AFTERGLOW_ROOT` to the paired Afterglow checkout. From the Tolglow directory, run the evidence checkout's `replay.sh candidate OUTPUT_DIRECTORY`. Set `CHROMIUM_PATH` to the Chrome or Chromium executable on your machine. The file browser-report.json contains the four release-browser results. The GIF shows a normal save through the guitar stem card.
