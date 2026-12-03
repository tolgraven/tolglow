# Spatial groups for an ungrouped look

Chromium capture head `85bedd82db2fb4f02d3c087a50b64a8b6c1ba8b2`, paired Afterglow
`b191f62a1a4f48bf97af9c85d461fa2254aa32e6`, OpenJDK 21.0.13. Four
focused JVM suites passed 79 tests and 1,775 assertions on `6bf94d7ebd45`. Nine look and DMX
digests matched across two serial captures and a capture with two effect
workers. The test rig uses two moving heads, one PAR and 140 strip pixels.
A capture sink keeps the complete DMX packet in memory.

```sh
AFTERGLOW_ROOT=/path/to/paired-afterglow lein test \
  tolglow.show.look-test tolglow.agent-observation-test \
  tolglow.lighting-capacity-test tolglow.lighting-activity-test
```

Chromium compared the displayed Studio Debug JSON and HTTP response with
`(show/look runtime)` on frames 6 and 7. One strip pixel had no authored
position. The host accepted a rig edit moving only the PAR along X, with
the same height. The look's mover bucket reported motion 0.557 in frame 6
and 0 in the first committed frame after the patch edit.

| Look group | Frame 6 | Frame 7 |
| --- | ---: | ---: |
| `spatial-left-1` | 69 | 69 |
| `spatial-left-3` | 1 | 0 |
| `spatial-left-5` | 2 | 2 |
| `spatial-right-1` | 70 | 70 |
| `spatial-right-3` | 0 | 1 |
| `spatial-unpositioned` | 1 | 1 |

[First Studio read](studio-spatial-look.png) · [After the edit](studio-spatial-look-after-edit.png) ·
[Captured values and asset digests](browser-look.json) · [Exact browser environment](browser-source.txt)

## Activity disabled

An ungrouped runtime launched its mover cue with the activity meter
disabled. The next look counted all 143 visible fixtures. The committed
state had no mover index, buffer or activity report, and each group
reported null motion. The scene-only activity mode also gates index
construction before the layout scans for authored groups, with a
regression covering scene-only, full, and scene-only in sequence.
[Runtime probe](activity-disabled.edn)

## Two-frame replay

The 4.2-second GIF uses only the two Chromium frames above. The decoder
recovered two distinct frames matching the independently palette-quantized
screenshots in sequence. [Replay](studio-spatial-look-replay.gif) ·
[Byte and frame verification](replay-verification.txt)

## Show owner cost

The local comparison used the show owner’s ordinary `show/tick!` path
with 512 pixels, 64 movers, two effect workers, activity enabled and
an in-memory sink. Linux OpenJDK 21.0.13 ran at C1. Each take warmed
72 ticks before measuring 144 unpaced ticks on an advancing virtual clock.
Baseline `d7d549bf1617` already had grouping and lacked the mover buffer.
The instrumented arm was `6bf94d7ebd45` with full activity scoring enabled.
The reader stayed idle during the timed interval.

| Take | Owner CPU p50 | Wall p95 | Allocated bytes p50 | Ticks over 25 ms |
| --- | ---: | ---: | ---: | ---: |
| Baseline 1 | 6.197 ms | 12.472 ms | 1,853,816 | 1 |
| Baseline 2 | 5.333 ms | 7.861 ms | 1,853,800 | 0 |
| Final 1 | 6.272 ms | 11.314 ms | 1,856,352 | 1 |
| Final 2 | 5.201 ms | 7.657 ms | 1,856,152 | 0 |

Both final takes retained 64 movement scalars. Final owner allocation
rose by 2,352–2,536 bytes at p50. The last full DMX packet and public
activity report digests matched in all four takes. CPU and wall times
varied between takes. [Baseline result](show-cost-baseline.log) ·
[Final result](show-cost-final.log) · [Runner](show-cost.clj)
