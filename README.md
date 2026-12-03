# Operator gesture trace

This capture runs Tolglow `e7cd9b4b19af2437e463d3a66cf8cf6b117fedb4` with CI-pinned Afterglow `a493e957b0fdb7cd9e59a42a3bd928948c629a6e`. Synthetic Push 3 User Mode MIDI runs through the production session and show owner. The replay uses fresh headless show owners. No physical hardware or lighting output is involved. [Tolglow #1133](https://github.com/tolgraven/tolglow/pull/1133)

![Raw and bounded replays, with the Accent restoration and integer steps](gesture-trace.png)

![Short replay of the same captured values with within-frame writes shown in order](gesture-replay.gif)

- Turn, Accent lift and an automation write all settled in one frame at 2.10 seconds. Ember went from 0.68 to 0.80, returned to 0.68 on the lift, then ended at 0.42 from automation. The trace contains the turn and restoration. Both replays submit the same separate automation write after them.
- Both replays deliver all 69 recorded writes with the same row ordering. Three integer writes in one frame remain exactly 3, 7, 2. The raw replay matches the original committed Ember values and dimmer bytes. The bounded replay differs by at most four dimmer counts out of 255.
- The continuous level track stores six values instead of 66. Its Transit UTF-8 representation falls from 11,897 to 10,889 bytes including all timing and owner metadata, an 8.47% saving. The largest value difference in the committed replay is 0.01484 against a 0.024 tolerance. These figures are for one track and this captured stroke.

[Raw Transit recording](raw-recording.transit.json) · [Packed curve](compact-curve.transit.json) · [MIDI packets, owner frames and replay data](replay.json) · [JVM result](verification.log)

Run the capture from a checkout of the revision above with the paired Afterglow source available. Pass the evidence directory to the script.

```bash
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main /path/to/replay.clj /path/to/evidence
python /path/to/plot.py
python /path/to/animate.py
```
