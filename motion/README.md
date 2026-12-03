# Push history navigation replay

The animation uses the Push 2 display renderer on the real views captured from the Tolglow device session. Its labels show translated MIDI input, two captured Undo LED packets, and the actual DMX dimmer byte from the capture sink. The Studio step submits `history/select` through the real Studio command route. No controller, audio device, or DMX output device is opened for the replay.

Both Push 2 and Push 3 exercise the same workflow. Each captures DMX `64 → 96 → 64 → 96 → 64 → 128 → 64 → 64 → 96`. The fork holds the dimmer at `64` and submits no history command. Selecting the original branch in Studio returns it to `96`.

The capture uses Tolglow `16cd16c1e6102247a013887d261d177f419c573f` and its CI-pinned Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`. Run `capture.clj` on the paired Tolglow development and test classpath with `TOLGLOW_PUSH_HISTORY_ARTIFACT` set to the output directory and those revisions in `TOLGLOW_PUSH_HISTORY_HEAD` and `TOLGLOW_PUSH_HISTORY_COMPANION`. Run `python3 render.py <output-directory>` with Pillow to compose the GIF.

[Animation](push-history-replay.gif) · [Capture receipt](receipt.json) · [Device replay](capture.clj) · [GIF layout](render.py)
