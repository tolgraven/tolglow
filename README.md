# Push 3 MPE palette replay

Tolglow `c828dfa98fbea8dd9e2fc7e752fba5012fffa612` and Afterglow `c49523e50d39ce865050f72da349be2d0dd31925` drove the real production Push screen route in Chromium 156. The Studio build used frontend sources identical to the already built `a5e4f0556c56` sources. The show and USB sink were memory-backed. The screen packer completed 235 header and 235 payload writes. All MIDI addresses and zones in this replay are synthetic fixtures.

![The first selected stop after its independent Glide and Slide](04-move-first-pad.png)

![Two held MPE pads, independent motion, reassignment, and encoder lift](mpe-palette-replay.gif)

Two held notes selected a blue and an amber stop. Pitch bend and CC74 for each member independently adjusted its stop. Releasing the first pad and pressing it on another member preserved its color and let the new member take over. Motion on the old channel left the draft intact. Encoder lift created one history node. Studio Undo returned HTTP 200 and restored the original three stops. A fresh pad launched Merlot. [Raw bytes, stop values and receipts](receipt.edn)

The follow-up guarded note router also consumes uncaptured member notes during an active or closing palette. Physical mode, channel and note addresses, motion direction, LEDs and screen appearance remain open. [Tolglow #529](https://github.com/tolgraven/tolglow/issues/529)

Run from the paired Tolglow source, with the production Studio build, the paired Afterglow path, Node and local Chromium available.

```sh
export NODE_PATH="$PWD/node_modules"
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main /path/to/capture.clj /existing/output-dir
```
