# Spatial groups for an ungrouped look

Tolglow `6bf94d7ebd4525d9cd00f70eb5049d907bbff197`, paired Afterglow
`b191f62a1a4f48bf97af9c85d461fa2254aa32e6`, OpenJDK 21.0.13. Four
focused JVM suites passed 79 tests and 1,775 assertions. Nine look and DMX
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
