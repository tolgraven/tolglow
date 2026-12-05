# Performer holds in Studio and the REPL

These captures show Studio’s **Debug → Agent observation → humans** section using the full observation profile. The harness runs a one-fixture preview show on loopback and submits real owner commands at fixed transport beats. It encodes ArtDMX into memory. No provider, controller, fixture or physical output is used.

At beat 2, a Push-sourced Accent gesture is still touching the control, and the REPL’s Level write is in grace through beat 8. An agent Level write is refused as `human-held`, and the dimmer byte stays at 102. At beat 4, the scripted performer lifts Accent and both rows show their grace ending at beat 8. At beat 8, both rows disappear and the agent’s Level write is accepted. The dimmer byte reaches 204.

The browser reads actual Studio HTTP snapshots and deltas. Each rendered `humans` section matches the REPL’s `show/agent-observation` for the same committed frame, including the digest. The harness reuses the Studio snapshot token in the REPL and the REPL token over Studio HTTP. It checks both page reads for `humans.holds`. The release and expiry deltas both report `human` and change the hold rows.

`active.png`, `released.png` and `expired.png` are Chromium captures of the actual Studio panel. `performer-holds-observation.png` crops the Snapshot pane of `active.png` for inline reading. The GIF crops the same pane from those three captures in order. `expiry-delta.png` shows the Studio panel after its expiry delta read and before its next full snapshot. `studio-*.json` records the captured responses, `repl-*.json` records the REPL snapshots, and `repl-receipt.json` records the command and cross-surface results.

## Reproduce

Use the Tolglow and Afterglow revisions in `repl-receipt.json`. In the Tolglow checkout, set `AFTERGLOW_ROOT` to the paired checkout. The capture used Java 21.0.13, Node 24.22.3 and Chromium 156.0.8078.79. Set `CHROMIUM_PATH` if your executable differs from `/usr/bin/chromium`. `animate.py` uses Pillow.

```bash
/path/to/evidence/reproduce.sh /path/to/evidence /path/to/output
```

The JVM ran Tolglow `6fc2d04f9ce0deb5dabf006ed931a3f3c7abec77` and Afterglow `66dde0b4e195f4138329d03d5c455d1dffe2c59f`. The production assets were built from the parent `9fc9dffbd496`, which has identical Studio, shared, JavaScript, static asset and build manifest sources. `studio-assets.sha256` records the asset hashes. The browser harness checks the bytes served by Studio against the local built JavaScript before opening the panel.
