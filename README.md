# Perform timeline keyboard zoom

The four stills show the real Perform timeline at its widest and closest settings, disconnected with the previous sample, and after reconnect and another keyboard zoom. The GIF adds captions to those captured frames.

Chromium used Tab, Enter and Space to traverse all eleven zoom levels. Focus stayed on the active button at both limits and during disconnect and reconnect. The replay observed 22 enabled zoom commands. Unavailable buttons sent zero commands. The clock kept advancing visibly. Chromium exposed one polite zoom status with “8 bars on each side of the playhead” while the clock remained ordinary text.

The optimized Studio used Tolglow `04d6509e0206c41823840527a100141965b65612` with Afterglow `baf6c3687ebb41400236971a99435c530fb2a937`. The release bundle and timeline stylesheet served by Ring matched their build hashes. Chromium measured every focus ring within the header and both button targets at 44 × 44 CSS pixels. The browser results record the ring width and offset at each checked focus position.

To replay on the paired checkout, run `npm ci` and `npm run studio:build`. Start the existing preview-output fixture with `lein run -m clojure.main qa-host.clj CONTROL`. Pass the port from `CONTROL/ready.json` to `CHROMIUM_PATH=/usr/bin/chromium TIMELINE_QA_ONLY=zoom-accessibility node dev/studio/timeline-browser-qa.mjs http://127.0.0.1:PORT OUT CONTROL`. Create `CONTROL/stop` to shut it down. [Preview fixture](https://github.com/tolgraven/tolglow/blob/3d76777a166937324cfea7c45306c2f286518d2e/qa-host.clj) · [Browser check](https://github.com/tolgraven/tolglow/blob/04d6509e0206c41823840527a100141965b65612/dev/studio/timeline-browser-qa.mjs)
