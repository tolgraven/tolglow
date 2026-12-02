# Edit a saved linked-knob envelope in Studio

Chromium opened the production Studio `/perform` route against a local Ring and Jetty show. The browser used the normal state WebSocket and Transit command endpoint. The REPL harness called `show/submit!` on the same live owner. The harness advanced show time in 25 ms increments at 120 BPM and captured ArtDMX in memory.

The baseline is `8c3370ece46042e45d7c97b9608cfde4add3bd66`, the reviewed head of #937. Its saved row displays timings but has no envelope edit control, so the baseline uses the REPL to perform the comparison edit. The candidate uses the saved row in Studio. The paired Afterglow revision is `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. Revision IDs, test counts, packet counts, and media checks are in [MANIFEST.json](MANIFEST.json).

Both runs start the same Ember dimmer move from the Studio slider. At beat 3, the saved attack changes from 8 to 9/2 beats. The outgoing and incoming plans share knob position 0.203125 and velocity 0.125 range per beat. The committed Ember Level stays at about 0.245536 and ArtDMX channel 1 stays at 63 on the edit frame. The new acceleration then takes effect and the dimmer settles at Level 7/8 and channel 1 value 223. The evidence compares all 141 captured packets with the REPL control.

The Studio command transmits the attack change as an exact ratio and carries the current release and acceleration in its precondition. The show owner retains the existing `{:bars 7/8}` release, `{:beats 3/4}` acceleration, `[1/8 7/8]` range, `[1/16 15/16]` input window, and link identity. Reopening the editor reads the committed values. An open clean editor follows a subsequent REPL update to a `5/8`-phrase release and `1/2`-beat acceleration. A dirty draft disables Save when those owner timings change and can reload the current envelope.

Invalid or out-of-range durations and acceleration with both stages absent show a local validation message and send no command. Clearing all continuous stages removes the envelope. Clearing both stages on a whole-number link saves an explicit empty envelope and retains `:integer` quantization. The stepped editor hides Accelerate. The browser also added a `3/4`-beat acceleration to a REPL-authored attack of exactly `1.234567890123456789M`. The untouched decimal remained exact in the command precondition and owner state, alongside the string cue ID `"ember-string"`.

The Chromium touch viewport was 390 × 844 CSS pixels. A tap focused Attack. At a 540 px height the earlier candidate kept focus behind the fixed bottom navigation. The final candidate scrolls the focused field above the bar. Chromium hit-testing confirmed the field remained interactive without any scroll from the harness. The timing fields wrapped into two rows without horizontal clipping, and each row control measured at least 44 px on both axes. The height change emulated space taken by a keyboard.

| Capture | Studio view |
| --- | --- |
| `envelope-before.png` | Baseline moving row with the saved envelope summary. |
| `envelope-after.png` | Candidate immediately after saving the `9/2`-beat attack while Ember is moving. |
| `envelope-mid-move.gif` | Six browser frames show the moving row, the edited attack, the same dimmer reading immediately after Save, and the continued rise. The GIF pauses on the edit for readability. |
| `envelope-repl-update.png` | A clean open editor displays the live REPL timing update. |
| `envelope-stepped.png` | The whole-number link shows both cleared stages when reopened. |
| `envelope-narrow.png` | The editor at 390 px with Attack focused after a tap. |
| `envelope-narrow-reduced.png` | Studio automatically keeps the focused input visible at a 540 px emulated keyboard-reduced height. |

## Reproduce

Use a Tolglow checkout with both revisions, the paired Afterglow checkout, Java, Leiningen, Node, Chromium, and Pillow. Set `CHROMIUM_PATH` if the executable is outside `/usr/bin/chromium`. Provide a scratch directory with room for npm and ClojureScript build output. An optional fifth argument to `replay.sh` reuses a release asset archive from the corresponding revision. Once the browser exits, the harness closes the loopback server and removes its scratch copy.

```bash
export AFTERGLOW_ROOT=/path/to/afterglow
root=/path/to/tolglow
output="$PWD/replayed"
baseline=8c3370ece46042e45d7c97b9608cfde4add3bd66
final=$(cat final-sha)
bash replay.sh "$root" "$output" baseline "$baseline"
bash replay.sh "$root" "$output" final "$final"
python3 render-media.py "$output"
# To replay only the focus and viewport checks, set TOL967_NARROW_ONLY=1 for the final command.
```

In a checkout at the candidate revision, `npm run studio:test` builds and runs the full Studio suite. The same compiled runner accepts `node -r ./dev/studio-node-globals.cjs target/studio-tests.js --test=tolglow.studio.knobs-test` for the focused suite.
