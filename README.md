# Checkpoint timeline verification

The loopback Studio show uses the optimized production browser bundle and the CI-pinned Afterglow revision. The show owner receives a trusted edit gesture on Ember and independent sequencer writes to Ice and the master. The first scheduled checkpoint contains master `0.32` and Ice `0.25`. A later checkpoint contains master `0.76` and Ice `0.78` with the same operator edit cursor and tree.

The browser checks that opening confirmation and canceling send zero restore requests and preserve committed state. Confirming the earlier checkpoint reaches the show owner, and both the master in Studio and the committed model return to the earlier values. Confirming a newer checkpoint returns to the later pair. The ordinary operator history still contains the original gesture. The 13-second desktop GIF uses 84 real Chromium screencast frames. The 390 px touch-viewport still also uses Chromium. The browser show runs in preview.

The JVM recovery tests separately use an injected lighting sink and input openers. They replace one archived dimmer byte with a marker, verify the sink receives newly rendered output after restore, and check that the archived marker never reaches it. The same tests check that capture and MIDI sync are not automatically reopened.

[Browser assertions and source pins](browser-receipt.json) · [Browser verification script](preview-browser.cjs) · [Loopback show setup](preview-owner.clj)


## Reproduce locally

Use the exact revisions in the browser receipt. The follow-up commit `f90b3dd2e57` changes only the JVM test fixture. The application files match the browser revision. In the Tolglow checkout, run `npm ci` followed by `AFTERGLOW_ROOT=/path/to/afterglow npm run studio:build`. With Java 21, Leiningen, Chromium at `/usr/bin/chromium` and FFmpeg on your path, run the replay script with the Tolglow checkout, Afterglow checkout and an output directory as its three arguments. [Replay runner](run.sh)
