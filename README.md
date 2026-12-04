# Linked audio LFO knobs and stem routing in Studio

Tolglow `48c5b51fb03c1e4b5d914c77d41f419f717b97ec` on master `a0df8d6f608291c1edec6615507a354a8b912e94`. Afterglow `36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924`. The original linked-knob draft #877 is preserved at `08e2316c1928f2d2ceb67ae67f8edecfe6dda868`.

- `stock/report.json` covers the original paced capture with both the bass envelope and synth cycle. It also covers the Studio turn, REPL turn, combined band and morph link, silence hold and narrow viewport.
- `parity/parity.json` records the typed `:swell` and `"swell"` controls, the actual smoothing-only Studio command, equal waveform tables at the held beat and the exact `4/3`-beat morph. The same show captures four synthesized stems. A guitar route added in Studio turns the keyword knob and changes the LFO band. A bass route added through the running REPL appears in Studio on the text knob. Patchbay saves and reopens both typed destinations.
- `ownership-browser.log` and `ack-first-browser.log` capture refusal, uncertain replies, retry without duplicate application, both confirmation orderings, replacement runtime and show epoch, and the link form reset.
- `saved-port-before.log` reproduces a saved keyword-named stem port that showed activity but did not feed either route. The focused JVM run loads the same graph, edits its knob route, and verifies both the knob and cue receive captured PCM while the keyword and unrelated typed source remain in the patch.
- `studio-test.log`, `studio-build.log`, and `focused-jvm.log` give the test and compilation results. `source.txt` and `bundle.sha256` identify the running release. The owner replays compare the served JavaScript with the built file.

The captures use headless Chromium with preview output and synthetic PCM.
