# Forecasting a last-good reload frame

This capture uses two synthetic RGB fixtures and one owner worker. At 125 ms of explicit show time, both version 2 definitions are accepted into the registry. One fails when evaluated. The owner renders the last-good effect versions for that frame, including the other fixture's resolved saw LFO. At 126 ms the other fixture's version 2 takes effect.

![Captured and forecast red bytes before, during and after a reload fallback](forecast-fallback.gif)

[Still image](forecast-fallback.png)

The committed values come from the runtime's in-memory DMX sink. The forecasts come from pure `prediction/frame` on the baseline and `show/hypothetical-frame` on the candidate. At the fallback frame, the deferred fixture's dimmer, red, green and blue bytes are `[51 77 0 0]` in the owner capture and the candidate. The baseline forecast gives `[51 230 0 0]` using the newly registered revision.

| Show sample | Owner capture | Baseline forecast | Candidate forecast |
| --- | ---: | ---: | ---: |
| 124 ms | 76 | 102 | 76 |
| 125 ms | 77 | 230 | 77 |
| 126 ms | 230 | 230 | 230 |

The table shows universe 1 channel 6, the deferred fixture's red byte. Every sample asserts that the forecast leaves owner state identity and capture history intact. The candidate matches all 512 captured bytes at each recorded sample. The renderer for the figure checks that the owner capture digests match across the two source pins. [Baseline raw capture](baseline.edn) · [Candidate raw capture](candidate.edn)

At 127 ms an authored multiply response of zero is active for both running
cues. The owner and candidate yield dimmer bytes `[0 0]`. The baseline
forecast yields `[51 51]`. The EDN records this fourth sample separately from
the media's reload sequence.

| Source | Commit |
| --- | --- |
| Tolglow baseline | `3097d6e878a736c8b1875bdba10496682c882f04` |
| Tolglow candidate | `19b985cc6e6cc0c925662ac65b9fff8135ace8a8` |
| Afterglow, both runs | `b191f62a1a4f48bf97af9c85d461fa2254aa32e6` |

## Reproduce

Run with the three source commits available in the local repository object stores. The capture uses JDK 21, the paired Leiningen project and Python with Pillow and DejaVu Sans. Use `TOLGLOW_CLASSPATH_FILE` with a resolved classpath from the pinned candidate for an offline run.

```sh
bash run.sh /path/to/tolglow /path/to/afterglow ./capture
```

The script exports the pinned source trees, uses only a capture sink and writes the two EDN files, their chart data, a PNG and a GIF. The millisecond values are explicit virtual clock inputs. The capture addresses the fallback frame and its neighboring samples. [Capture harness](capture.clj) · [Runner](run.sh) · [Figure generator](draw.py)

The focused source suites cover the committed-input forecast, authored response envelopes, transport pause and held-position packet comparisons. The capture ran on OpenJDK 21.0.13.

```sh
AFTERGLOW_ROOT=/path/to/afterglow lein test \
  tolglow.automation.prediction-test tolglow.position-hold-test \
  tolglow.studio.aim-paths-host-test \
  tolglow.automation.policy-test tolglow.lighting-budget-test \
  tolglow.effects.state-migration-test tolglow.effects.modulation-reload-test \
  tolglow.block-bindings-test tolglow.composition.response-test \
  tolglow.transport-pause-test
```
