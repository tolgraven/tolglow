# Scheduled instance end during overlapping performer holds

This is a deterministic show-owner replay with a single cue, a 120 BPM transport and an in-memory ArtDMX sink. No controller or fixture was connected. The diagram plots bytes from the encoded packets for universe 1, channel 1.

An operator begins a Push-sourced Accent gesture at beat 1. At beat 4 a REPL write starts a five-bar Level ramp from zero to full. The ramp reaches full at beat 24 and its grace ends on beat 28. The operator lifts Accent at beat 5. While both holds exist, one run uses the published `schedule_events` tool to post `instance/end` for beat 12. A separate run uses the same tool to post an end for beat 28 and the real owner's `:schedule/move` command to try moving it to beat 12.

The baseline accepts both early requests, then cancels each at beat 12 as human-held. The candidate refuses each at admission and names the Level hold ending at beat 28. The refused move leaves the existing event at beat 28, where it fires. This preserves the operator's dimmer output until the original end. Both captures measure byte 102 at beat 12 and 255 at beat 24.

- Baseline Tolglow `78710fc4310ec1e2d7efb15ff41032e0eaeb966e`
- Candidate Tolglow `55bf13da29115cb99d8c9116d1c2a8966b5306a1`
- Paired Afterglow `66dde0b4e195f4138329d03d5c455d1dffe2c59f`, using JDK 21 and Clojure 1.12.7 for both runs

## Reproduce

Start from each listed Tolglow checkout with the listed Afterglow checkout configured as `AFTERGLOW_ROOT`. Supply the directory containing these files as `evidence_dir`. Run with `run=baseline` on the baseline and `run=candidate` on the candidate.

```bash
classpath=$(lein classpath)
java -Djava.awt.headless=true -cp "$classpath" clojure.main "$evidence_dir/replay.clj" \
  "$run" "$(git rev-parse HEAD)" "$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)" "$evidence_dir/$run.json"
```

The replay asserts both admission outcomes, retained timing, due-beat behavior and key dimmer bytes before writing JSON. Once both JSON files exist, run `python "$evidence_dir/draw.py" "$evidence_dir"` to regenerate the still and five-frame GIF. Drawing requires Pillow and DejaVu Sans. The animation highlights the separate post and move replays, then the sampled output and the retained event.
