# Studio goal draft and save acknowledgement

Tolglow `cc00c5af081ff180c416b8fd15b633ac6ffaf869` and Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee` ran the preview-only show behind the real Jetty listener. The optimized Studio was exercised in Chromium on Linux. The only output sink discarded frames.

1. Edit Bridge in the Goals panel and click **Save goal**. Let the server accept the save and publish the card update. Hold the HTTP response at the browser.
2. Type additional text in the open editor and release the acknowledgement. The editor keeps the newer draft, and **Save goal** becomes available. The card still shows the text from the first save.
3. Save the rest of the text. The show owner returns Bridge at revision 3 with the additional text. Studio closes the editor after installing that projection.
4. Remove Bridge from its card. The completed editor stays closed, and the remaining cards show Opening and Finale. The show owner confirms the removal.

The local Studio suite at this revision passed 716 tests and 5,564 assertions. It exercises both acknowledgement and projection orderings, typing between them, the response from a newly created goal, and a projection that coalesces a save and subsequent removal.

## Replay recipe

Use Java 21, Leiningen, Node, Chromium and the two source revisions above. Run these commands from the Tolglow checkout. Set `media` to this directory's absolute path.

```sh
export AFTERGLOW_ROOT=/path/to/afterglow
export CHROMIUM_PATH=/usr/bin/chromium
media=/path/to/goal-save
npm ci
npm run studio:build
cp "$media/replay-goal-save.mjs" ./replay-goal-save.mjs
mkdir -p target/goal-save
lein with-profile +dev trampoline run -m clojure.main \
  "$media/replay-goal-save.clj" fixed target/goal-save
```

[Draft preserved after acknowledgement](draft-kept-after-ack.png) · [Editor closed after removal](editor-closed-after-removal.png) · [Build and browser receipt](results.txt)
