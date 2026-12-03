# Push Audio footer replay

Chromium at 960 × 160 loaded the production Push display and received the same eight encoder slots through `tolglowPushDisplay.update`. The fixture uses generated audio and no encoder touches. The replay compares the rendered waveform and each footer value. It then changes Tilt to `-0.25` and checks that the other seven readouts stay the same.

The before image uses the production bundle at `407879273c21721b6db00a8c8104f606b8f5d759`. Its Studio and shared sources, resources, package and build configuration match master `a0964981670e3f722a056b872849785147eb8288`. The after image uses the production bundle at `02ecc6051b8fe949413bbb2093dd04575f1e9870`, paired with Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`. The final branch `4c9f2697abf6f3311568c1c33cf037e0ba8d40bd` adjusts only the regression assertion's HTML matching.

![Previous display with each offset tuple clipped](before.png)

![Updated display with the individual Pan, Tilt, Roll and Spread values](after.png)

[Render measurements](receipt.json) · [Replay script](replay.cjs)

## Tilt-only motion

The production display receives two additional snapshots. Tilt changes from `-0.5` to `-0.25` and returns to `-0.5`. The seven other values and waveform match on every frame. Comparing the original Chromium screenshots confines the changed pixels to the Tilt readout. The last screenshot matches the first pixel for pixel. The 4.9-second animation presents those three screenshots with holds long enough to read each value. It uses software rendering and injected display data.

![Tilt changes to minus 0.25 and returns to minus 0.5 while the other encoder values remain steady](tilt-update.gif)

[Pixel comparison and timings](motion-receipt.json) · [Animation script](make-motion.py)
