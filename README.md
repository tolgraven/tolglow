# Studio Pulse width and edge slope

The replay launches Breathe in a capture-only show, attaches Pulse to Level and
opens its Source editor. Keyboard choice stages a two-beat period with width
`1/3`. The live binding retains its four-beat period until Update. The preview
samples the draft through Studio’s waveform endpoint. A separate slope edit
stages `2/3`, and Cancel preserves the committed width and sharp edges. The
replay then applies that slope from a 390 px touch viewport and checks that the
owner retains the width, endpoints and phase settings. Replacing the Pulse with
Sine through the REPL removes both shape axes.

![Studio showing the staged two-beat period and one-third Pulse width](studio-waveform-shape.png)

![Studio replay staging width and slope with the resulting waveform preview](studio-waveform-shape.gif)

[Exact revisions](revisions.txt) · [Browser and owner receipts](verified.json) · [Browser log](browser.log)

With the linked revisions checked out, run `npm ci` and `npm run studio:build`.
Copy `waveform-shape-picker-qa.mjs` into the checkout’s `dev/studio` folder so it
can resolve the pinned npm dependencies. Then run the capture-only fixture from the
Tolglow checkout with `AFTERGLOW_ROOT` configured.

```sh
classpath="$(lein classpath):test"
java -Djava.awt.headless=true -cp "$classpath" clojure.main /path/to/replay.clj dev/studio/waveform-shape-picker-qa.mjs ./capture
python3 /path/to/compose.py ./capture ./evidence
```
