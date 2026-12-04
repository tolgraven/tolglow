# Push LFO period picker

The replay launches a capture-only cue named Ember and binds Level to a sine LFO at
`1/2` beat, and opens Period while the Level encoder is held. Column 1 at the
3-cycle row stages `1/3` beat per cycle. Apply updates the owner. Reopening
shows the committed `1/3` and clears the draft highlight. Staging a 16-beat
period and lifting the encoder leaves the committed `1/3` in place.

The Push 2 capture uses its Wayang renderer and complete pad map. The Push 3
capture uses the production tethered browser worker and a virtual User Mode
capture with eight available pads. Gaps are unmapped physical positions.
The test feeds capture MIDI input, reads actual controller LED/semantic feedback,
and uses no physical outputs. [Issue #473](https://github.com/tolgraven/tolglow/issues/473)

![Staging a third of a beat on the native Push 2 and tethered Push 3 displays](push-period-picker.png)

![Opening, staging and applying the period on both Push profiles](push-period-picker.gif)

[Exact revisions](revisions.txt) · [Owner and MIDI receipts](gestures.edn) ·
[Display receipts](displays.edn)

With these revisions checked out, Leiningen and `AFTERGLOW_ROOT` configured,
and `npm ci` plus `npm run studio:build` complete:

```sh
classpath="$(lein classpath):test"
java -Djava.awt.headless=true -cp "$classpath" clojure.main /path/to/record.clj ./frames.transit.json
CHROMIUM_PATH=/usr/bin/chromium java -Djava.awt.headless=true -cp "$classpath" clojure.main /path/to/render.clj ./frames.transit.json ./display-frames
python3 /path/to/compose.py ./display-frames ./evidence
```
