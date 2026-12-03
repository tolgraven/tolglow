# Push 3 color and gradient palette

The replay uses Tolglow `80d8eb1f7b6916835f6a0fe54fc96f5b1779ec5b` over the merged staged-launch integration and Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`. Chromium 156 captured the production 960 × 160 Push display over its normal Ring route. The screen packer sent 219 header and 219 payload writes to a memory-backed USB sink. The production Studio and compute-worker builds completed with zero warnings.

![Two selected gradient stops and the resulting ramp](05-gradient-two-stops.png)

![Color palette, gradient selection and return to the cue grid](palette-replay.gif)

Synthetic Poly Aftertouch MIDI chose a yellow tint on Ember, then pressed one blue pad and one amber pad while the Gradient encoder stayed touched. The admitted value stayed at its original three stops while the display showed the draft. Lifting the encoder wrote one history node with two stops. Late pad releases added no edit. Studio Undo returned HTTP 200 and restored the original stops and positions. The next fresh tap on the restored cue grid launched Merlot. [Replay receipt](receipt.edn)

The JVM replays also exercise Mono Aftertouch, two pad presses before the intermediate redraw receipt, a press before the first receipt, pressure, repeated edges, and a competing parameter write. The physical checks, LED feedback and rotating-member MPE Glide and Slide remain in [Tolglow #529](https://github.com/tolgraven/tolglow/issues/529).

To reproduce, build the paired source with `npm ci` and `npm run studio:build`. With `AFTERGLOW_ROOT` set to the paired checkout, run from Tolglow using Leiningen, Node and local Chromium.

```sh
export NODE_PATH="$PWD/node_modules"
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main /path/to/capture.clj /existing/output-dir
```
