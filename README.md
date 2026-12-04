# Push LFO width and slope displays

The replay opens a captured Push 2 session and a virtual Push 3 User Mode session in Poly Aftertouch with a partial pad layout. It launches Ember, attaches a Pulse LFO to Level and enters the width and edge-slope modes with the Period button. Each view comes from the running session's feedback. The capture passes the native view through the Wayang transport with an in-memory backend and the tethered view through the production Chromium worker. Both frames are 960 × 160.

The width pad at `[3 4]` stages an eight-beat period and one-third width while the show retains its half-beat period and one-quarter width. Apply commits the new period and width and preserves the edge slope. The slope pad at `[0 2]` stages a one-beat period and two-thirds edge slope. Lifting cancels the draft. A fresh hold and Apply commit those values and preserve the one-third width. [Owner receipts](receipts.edn) · [Display frame receipts](displays.edn)

![Staged pulse width on the two Push displays](push-shape-width.png)

![Staged pulse edge slope on the two Push displays](push-shape-slope.png)

![Virtual Push waveform picker from initial width through committed slope](push-shape-picker.gif)

## Capture provenance

These frames came from Tolglow `b3499b20c48da6123601888c53cc7147075cb4ba` paired with Afterglow `3261bae1095ad10cc54da229b08ed29c85299542`. The Push profiles, held picker, show integration, native and tethered renderers, shared display labels, stylesheet and capture worker are byte-identical at final Tolglow `3e012f56a77a775f8bde079f69a6cfa01c2491e0`. [Revisions](revisions.txt) · [Matching source digests](source.sha256)

The final revision shares shape capability projection with Studio's Attach and Switch Waveform drafts. It also updates launch-relative moves for saved Pulse versions and retains the shader guard for edges below the normal float range. The browser bundle digest identifies the optimized build actually captured from `b3499b20c48`. [Captured asset digests](assets.sha256)

A controller replay on `3e012f56a77` returned the same owner receipts and projected display values for both devices.

## Reproduce

Check out the capture revisions in `revisions.txt`, point `AFTERGLOW_ROOT` at the paired Afterglow checkout, and run `npm ci` and `npm run studio:build` in the Tolglow checkout. Use the dependency environment that supplies Leiningen and Chromium. The capture uses in-memory device transports and a loopback browser endpoint.

```sh
classpath="$(lein classpath):test"
java -Djava.awt.headless=true -cp "$classpath" clojure.main /path/to/record.clj ./shape-frames.transit.json
CHROMIUM_PATH=/usr/bin/chromium java -Djava.awt.headless=true -cp "$classpath" clojure.main /path/to/render.clj ./shape-frames.transit.json ./display-frames
python3 /path/to/compose.py ./display-frames ./shape-evidence
```
