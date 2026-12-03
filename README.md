# Push vector panel between touches

Chromium renders four phases at 960 × 160. The display first lights the X encoder, then shows the same four-slot takeover with all touches released. A touch on Z changes its readout to 0.9. The final snapshot closes the takeover and shows the ordinary parameter bank. The replay starts with the generated Studio fixture from Tolglow’s JVM vector-encoder test and supplies each state through the production browser display's `update` entry point. The two unused encoder columns expose the width bug. The states are injected software snapshots.

## Last encoder lifted

![Before: four duplicate nested rings replace the active panel](before-linger.png)

![After: X, Y, Z and W remain centered over the assigned encoders](after-linger.png)

The 6.2-second replay holds each captured state for comparison. The released screen is on top and the fixed screen is below.

![Touch, lift, touch Z, and expiry on the released and fixed displays](vector-panel-comparison.gif)

The before renderer was built at `02ecc6051b8fe949413bbb2093dd04575f1e9870` and matches the Push display source and CSS on master `c07275596729f942740952f236e1d64846cf3657`. The updated renderer was built at `5cd9404bb4c61246799009c01baa990191049197`. Both use paired Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`.

[Panel and encoder measurements](receipt.json) · [Browser replay](replay.cjs) · [Animation script](make-comparison.py)
