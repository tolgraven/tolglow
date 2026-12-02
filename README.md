# Staged Studio command receipts

Product issue [#985](https://github.com/tolgraven/tolglow/issues/985) follows the staged cue work in [#913](https://github.com/tolgraven/tolglow/pull/913). The initial reproduced gap is recorded on [#477](https://github.com/tolgraven/tolglow/issues/477#issuecomment-7358926258).

The draft pins Tolglow `17c6a5676bac5075b9d66a1d8caf748a5093d6b7` and paired Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. The six runtime cases and optimized build ran at `bf21b28ae62b410f103d62ac20ee6cd1b4d8c493`. The draft adds status text wrapping and a browser geometry check to that revision. Its Clojure, ClojureScript and compiled JavaScript inputs match the tested revision. The optimized browser uses the real Ring listener, show owner and WebSocket. The separate loopback fixture advances the owner and records queue entries and replies.

## Reproduce

Set `AFTERGLOW_ROOT` to the pinned companion checkout. Build the Studio assets, then run the Playwright harness against the configured Chromium binary.

```sh
npm ci
npm run studio:build
CHROMIUM_PATH=/usr/bin/chromium lein run -m tolglow.qa.cue-staging-admission-browser /tmp/staged-owner-results
```

The admitted late-edit case leaves the server's bare HTTP pending reply intact and removes the browser abort signal for that one edit so it can receive the reply. The late Launch case drops the actual server reply after the owner has admitted the request. Two separate cases abort Open and Cancel before forwarding and verify the owner queue did not receive them. The HTTP-first case buffers real WebSocket frames while a same-ID stage is replaced.

The exact JVM run passed 97 tests and 1,123 assertions, including real Jetty HTTP, WebSocket resync, epoch restart and rejection of an old epoch arriving after restart. The JVM transcript is `final/jvm.log`.

The production Studio and compute-worker builds completed with zero warnings. The Studio test suite passed 701 tests and 5,417 assertions. Its compiler emitted two type-inference warnings in unchanged source files. The browser runner checked all six compiled asset hashes before opening Chromium 156. The transcripts and hash manifest are in `final/`.

All six Chromium cases passed. Studio displayed the late owner refusal after Perform reopened. Sage's admitted edit released one grid launch, which fired at beat 88 with level 0.4. A replacement opening cleared the earlier refusal even when HTTP finished before the WebSocket. Check sent one resync and zero mutations. Stopping an Open wait sent no command. Retrying Cancel reused the exact command and stage sequence. The per-case browser receipts and rendered screenshots are in `final/`.

The targeted Chromium check ran on the exact draft. Before wrapping, the confirmation text occupied one line and exceeded the visible panel bounds by 34.0625 px. The updated card used two lines with zero horizontal overflow. The same run verified the stage opening guard and recorded one resync and zero mutations from Check show status. The rendered card, measurements and verified asset hashes are in `layout/`.
