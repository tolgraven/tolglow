# Push 3 color and gradient palette

The replay uses Tolglow `a5e4f0556c56005cf3ab1a0c71c010eaaf6c6eb9` over the merged staged-launch integration and Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`. Chromium 156 captured the production 960 × 160 Push display over its normal Ring route. The screen packer sent 182 header and 182 payload writes to a memory-backed USB sink. The production Studio and compute-worker builds completed with zero warnings.

![Two selected gradient stops and the resulting ramp](05-gradient-two-stops.png)

![Color palette, gradient selection and return to the cue grid](palette-replay.gif)

Synthetic Poly Aftertouch MIDI chose a yellow tint on Ember, then pressed one blue pad and one amber pad while the Gradient encoder stayed touched. The admitted value stayed at its original three stops while the display showed the draft. Lifting the encoder wrote one history node with two stops. Late pad releases added no edit. Studio Undo returned HTTP 200 and restored the original stops and positions. The next fresh tap on the restored cue grid launched Merlot. [Replay receipt](receipt.edn)

The captured MIDI output recorded distinct configured palette velocities 21 and 22 for the blue and amber pads. The two draft redraws sent no additional pad MIDI. Closing issued 64 note-offs. These are bytes captured from the software transport.

The JVM replays also exercise Mono Aftertouch, two pad presses before the intermediate redraw receipt, a press before the first receipt, pressure, repeated edges, and a competing parameter write. The physical checks, LED feedback and rotating-member MPE Glide and Slide remain in [Tolglow #529](https://github.com/tolgraven/tolglow/issues/529).

To reproduce, build the paired source with `npm ci` and `npm run studio:build`. With `AFTERGLOW_ROOT` set to the paired checkout, run from Tolglow using Leiningen, Node and local Chromium.

```sh
export NODE_PATH="$PWD/node_modules"
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main /path/to/capture.clj /existing/output-dir
```
