# XR8 source fixture evidence

The installed 2023 gig rig already carries portable strobe metadata for two Cameo modes. The CLTW600RGBW in 7-CH Mode_2 and the CLTW600RGB in 6-CH 2 both use channel 2 for the regular strobe band. Bytes 0–5 and 251–255 select open, 6–10 select closed, and 11–250 select periodic strobe. The RGBW manual gives a nominal 1–30 Hz band. The RGB manual gives 0–30 Hz. The separate channel 3 controls flash duration. Its documented range starts at 1 ms for RGBW and 0 ms for RGB and ends at 510 ms for both. [Cameo RGBW manual REV 04, page 66](https://www.cameolight.com/en/downloads/file/id/-1277850254#page=66) · [Cameo RGB control table, page 4](https://www.cameolight.com/en/downloads/file/id/-687888218#page=4) · [Pinned venue definitions](https://github.com/tolgraven/tolglow/blob/4c99f6e94e52e42f12c8c833dc4b9559b20469eb/src/tolglow/venues/gig_2023.clj#L26-L59)

Mode matters even for the same model. The RGBW manual places random, ramp and break functions in bytes 11–127 of 7-CH Mode_1. A fixed periodic fallback needs the precise mode and function band. The manuals give endpoints and direction for the regular band. The middle-byte frequency curve and the interaction of flash duration with repetition remain unmeasured. [Cameo RGBW mode tables](https://www.cameolight.com/en/downloads/file/id/-1277850254#page=66)

![Static diagram of the Cameo Mode 2 shutter ranges, including open and closed ranges at the low end and open at byte 255.](strobe-mode-bands.png)

## Source packet replay

Tolglow `4c99f6e94e52` and Afterglow `b191f62a1a4f` fed an in-memory sink for nine accepted cue launches. The owner captured the packed coarse DMX byte before the fixture would interpret it. Both patched sources matched the documented bands in all 18 observations.

| Fixture | Universe and slot | Nominal periodic band | Observed function at drive `1.0` |
| --- | --- | --- | --- |
| `:wash-5`, CLTW600RGBW 7-CH Mode_2 | U1, slot 330 | 1–30 Hz | Byte 255, open |
| `:wash-2-1`, CLTW600RGB 6-CH 2 | U1, slot 358 | 0–30 Hz | Byte 255, open |

Drive `0.6` packed to byte 153 on both. The test checks emitted endpoints and open/closed boundaries, the configured function's nominal rate bounds, and the unchanged duration byte of zero. It observes DMX and software interpretation. Optical flash frequency and duty were outside the capture.

## Input for the first conversion

A small first case can use `:wash-5` with its pinned 7-CH Mode_2 and a single static `:replace` strobe write packing to byte 11, the documented 1 Hz endpoint. Preserve the authored color and dimmer level on a matched target without its own strobe. The target pulse can use an explicitly reported duty approximation. This avoids inferring the middle-byte curve, treating open or closed bytes as rates, or translating mode-specific random or sound behavior.

XR8 requires the delivered-output guard from #836. The guard remains in archived #897. The pinned master dispatcher still returns `:unsupported-attribute` for `:strobe`. The separate capture shows the archived guard clipping an already translated equivalent pulse and establishes a fixture for the eventual end-to-end XR8 check. [XR8 contract](https://github.com/tolgraven/tolglow/blob/4c99f6e94e52e42f12c8c833dc4b9559b20469eb/docs/research/native-agent/cross-rig.md#L175-L178) · [Guard dependency](https://github.com/tolgraven/tolglow/issues/836#issuecomment-7384152720) · [Equivalent-pulse outcome](https://github.com/tolgraven/tolglow/issues/884#issuecomment-7387369427)

```bash
TOLGLOW_GRAPH_ROOT=/path/to/tolglow \
AFTERGLOW_GRAPH_ROOT=/path/to/afterglow \
bash run-capture.sh
```

The script uses offline Leiningen and writes `source-packet-rows.edn`. Both commits must exist in the local repository object stores.
