# Qualify a strobe translation at 40 frames per second

The positive source is `:beam-1` from the showcase rig. Its 13-channel RGBW moving beam profile maps the end of its regular shutter-strobe band to 10 Hz. The source cue writes white, full dimmer and a static shutter value. The owner sends byte 131 at U1 slot 7. The capture observes the command byte. The fixture profile supplies the nominal rate. [Showcase fixture profile](https://github.com/tolgraven/tolglow/blob/2b0dbd45d3a52b8569ad0d9e6fb746122eb3946c/src/tolglow/showcase/rig.clj#L21-L39)

The public `capability-substitution/candidates` API offers `:dimmer-pulse` in `xrig-rules/1`. It auditions the generated cue, reports a nominal 10 Hz pulse with an approximate 50% duty and marks delivery as frame-quantized. The target uses one or seven of the same eight equal-capacity RGB washes with virtual dimmers. Guard-off and guard-on arms use the same translated definitions.

| Target | Launch source | Guard | Peak bright rises per rolling second |
| --- | --- | --- | ---: |
| One wash | Agent | Off | 10 |
| One wash | Agent | On | 10 |
| Seven washes | Agent | Off | 10 |
| Seven washes | Agent | On | 3 |
| Seven washes | Push | On | 10 |

A bright rise is a sampled red DMX byte crossing upward through 127, including the opening transition from black. Each target arm has 96 packets at 25 ms owner-clock intervals. The area proxy is 12.5% for a single wash and 87.5% for seven. With the guard off, the nominal 10 Hz cue delivered 24 rises and spent 48 packets at byte 255. The complete packets match between both small agent arms and between the large agent guard-off and Push guard-on arms. The bystander's blue byte matches between both large agent arms. The seven-wash guard-on arm held 33 high packets from byte 255 to 24 and emitted a committed `:flash-guard` event.

The faster source is `:wash-5` from the 2023 gig rig, a Cameo Thunder Wash 600 RGBW in 7-CH Mode_2. It sends hardware-strobe byte 250 at U1 slot 330, the manual's nominal 30 Hz endpoint. At a known 40 frames/s the translator refuses a dimmer candidate because separate bright and dark frames at this cadence can represent at most 20 pulses/s. Without a supplied frame rate the report says `:unknown-frame-rate`. Running that unknown-cadence candidate in memory at 40 ticks/s with the guard off produced 25 rises with a peak of 11 bright rises/s. All lighting output went to memory. [Cameo fixture and manual evidence](https://github.com/tolgraven/tolglow/tree/49ef2ec4acb940484b96229f2317a1404cfa0267)

![Captured DMX traces. On one wash the 10 Hz cue matches with the guard off and on. With seven washes the guard holds most of the bright rises. The bottom panel shows packet aliasing when a nominal 30 Hz pulse is sampled at 40 frames/s.](translated-strobe.png)

- `summary.edn` carries both source bytes, translated definitions, admission looks, cadence reports, rise times and guard events.
- `packet-trace.csv` carries the target red byte per arm per tick.
- `packets.edn.gz` carries both full source packets and each whole target-arm packet and guard report.
- `focused.log` carries the capability substitution and flash guard regression results. The two namespaces passed 51 tests and 1,113 assertions on JDK 21 against Afterglow `b191f62a1a4f`.
- `baseline.log` records the missing public dispatcher at the base. `capture.log` records the replay after the XR8 change.

The baseline is landed #1110 at `2b0dbd45d3a5`. The capture uses its guard through XR8 at `e45d1bac5f3a11f09e0c07349d5f81db9ff6ea04`. Optical response, duty and physical timing remain unmeasured. Guard changes beyond this direct agent launch are tracked in [#836](https://github.com/tolgraven/tolglow/issues/836).

## Replay

Use Leiningen 2.13.1 with JDK 21, offline dependencies and both repositories available locally. Export the repository paths and XR8 commit before invoking the script.

```bash
TOLGLOW_GRAPH_ROOT=/path/to/tolglow \
AFTERGLOW_GRAPH_ROOT=/path/to/afterglow \
TOLGLOW_CAPTURE_REF=e45d1bac5f3a11f09e0c07349d5f81db9ff6ea04 \
bash run-capture.sh
python plot.py
```
