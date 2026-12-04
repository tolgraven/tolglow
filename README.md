# Tolglow #1191 beat-boundary capture

![At the 2,500 ms render tick, the baseline cue was pending and the corrected cue fired. The corrected ArtDmx channels 1 and 3 changed from zero to 255 and 204 at that tick. The baseline bytes changed 25 ms later.](beat-5-capture.png)

[4.6-second replay](beat-5-replay.gif) · [Full text description](alt-text.txt)

The replay highlights the same three measured ticks in slow motion. The JVM show owner received explicit tick times. Its in-process capture sink serialized universe 1 with Afterglow's ArtDmx encoder and recorded packet offsets 18–21, corresponding to DMX channels 1–4. The image uses channels 1 and 3 for the cue and scheduled parameter set. Hardware timing was unmeasured.

## Regular 25 ms ticks at 120 BPM

| Due event | Tick | Baseline owner beat and DMX channels 1–4 | Corrected owner beat and DMX channels 1–4 |
| --- | ---: | --- | --- |
| Beat 5 cue and scheduled set | 2,500 ms | `4.99999999999999` · `[0 0 0 0]` | `5.0` · `[255 0 204 0]` |
| Beat 8 cue and ramp start | 4,000 ms | `7.99999999999998` · `[255 0 204 0]` | `8.0` · `[255 255 204 0]` |
| Beat 9 ramp endpoint | 4,500 ms | `8.999999999999993` · `[255 255 204 242]` | `9.0` · `[255 255 204 255]` |

The baseline launched the two cues and reached the ramp endpoint one tick later. With sparse ticks, both source revisions already hit the same target samples.

## Tempo changes and the sample before beat 5

With tempo changes at 1,000 and 5,875 ms, the corrected render reached beat 5 at 3,250 ms, beat 8 at 5,500 ms, and the ramp endpoint at 6,375 ms. The baseline launched those cues at 3,275 and 5,525 ms and completed the ramp at 6,425 ms.

In a separate 120 BPM run, the baseline fired at `2499.9999999999995` ms, the representable timestamp immediately before `2500.0` ms. The corrected cue stayed pending with bytes `[0 0 0 0]` at that sample and fired with bytes `[255 0 204 0]` at `2500.0` ms.

## Source revisions

Both runs used archived source and resources with Java 21.0.13.

| Component | Revision |
| --- | --- |
| Tolglow baseline | `4a5417e62a660fc2f162ed2c92735edf15d91200` |
| Tolglow correction | `b7e164ae694b0fe53d1537155fa392ece5416f01` |
| Afterglow for both runs | `dde534b4618eab0747e04ef53177df9b087c9127` |

The clean baseline's regular and tempo traces matched the earlier captures byte for byte. The earlier regular probe and its trace were published at `33fb992a4e8897916aebd1701c252241cb53baaa`.

## Reproduce

From a full Tolglow checkout with the pinned companion available, save the output of `AFTERGLOW_ROOT=/path/to/afterglow lein classpath` to a file. The runner takes only the dependency JAR paths from that file and uses the explicit source revisions for both repositories. Run from this package directory.

```sh
tol_repo=/path/to/tolglow
ag_repo=/path/to/afterglow
dependency_file=/path/to/lein-classpath.txt
ag_rev=dde534b4618eab0747e04ef53177df9b087c9127

./capture.sh "$tol_repo" 4a5417e62a660fc2f162ed2c92735edf15d91200 \
  "$ag_repo" "$ag_rev" "$dependency_file" baseline
./capture.sh "$tol_repo" b7e164ae694b0fe53d1537155fa392ece5416f01 \
  "$ag_repo" "$ag_rev" "$dependency_file" candidate
python render.py
```

`render.py` requires Pillow and the Noto Sans and DejaVu Sans Mono font files. The probe sources are in [probes](probes/). Each run records its revisions and Java version, alongside the [baseline traces](baseline/) and [corrected traces](candidate/). File hashes are in [SHA256SUMS](SHA256SUMS).
