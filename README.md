# Studio Capture download rehearsal

The capture-only owner uses Tolglow `6aaf0f000a1805abab005af93e7a26afb28403d4` and Afterglow `dde534b4618eab0747e04ef53177df9b087c9127`. It runs one wash cue through the show API and exports a MIDI file. It uses a loopback Ring server and an in-memory output sink.

The browser freezes on take 1 while the REPL saves take 2. Fetching the frozen page’s saved link must give HTTP 409. Resuming the page lets the server push take 2. Clicking its link must download exactly the bytes and filename exported by the same show through the REPL. The GIF alternates the two panel captures. Timing and hardware input are outside this check.

## Replay

Check out the listed source revisions with Afterglow beside Tolglow, or set `AFTERGLOW_ROOT`. In the Tolglow checkout, run `npm ci` and `npm run studio:build`. Set `CHROME_BIN` to the installed Chromium or Google Chrome executable. Run `bash /path/to/evidence/root-1168-replay.sh` from the Tolglow checkout. The script resolves the project classpath using Leiningen and writes the screenshots under `target/capture-replay`.
