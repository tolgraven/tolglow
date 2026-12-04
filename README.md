# Studio LFO update recovery

The GIF uses three screenshots of the production Chromium replay. First, Studio stages an exact period of 1/3 beat. A REPL command replaces the source while delivery of one real owner projection is delayed. Studio refuses the stale Apply, asks the open socket for a new snapshot, and shows the replacement triangle with its two-bar period, phase and endpoints. The detachment screenshot shows Studio offering Attach after a second refused Apply.

The replay used the source revisions in `revisions.txt` and the assets in `bundle-sha256.txt`. It exercised the real typed Ring endpoint and the preview show owner. Owner payloads, response reasons and socket reads are in [the browser report](report.json).

With the pinned Afterglow checkout and Node dependencies installed, run `npm run studio:build`, then `lein run -m tolglow.qa.waveform-period-studio` from Tolglow. Set `CHROMIUM_PATH` if the executable differs from `/usr/bin/chromium`.
