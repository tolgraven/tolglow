# Translated cue flash-guard capture

Current Tolglow master `4c99f6e94e52` generated a `:blocks` candidate using its published density fallback, with Afterglow `b191f62a1a4f`. The candidate expands one RGB wash’s authored dimmer pulse to a 32-pixel RGB strip. Its color and dimmer expressions are identical to the authored cue. The public candidate dispatcher returns `:unsupported-attribute` for `:strobe`, so this fixture uses a directly authored equivalent pulse to isolate delivered-output enforcement. [Master candidate dispatcher](https://github.com/tolgraven/tolglow/blob/4c99f6e94e52e42f12c8c833dc4b9559b20469eb/src/tolglow/rig/capability_substitution.clj#L1019-L1029)

The archived owner from draft #897 at `c506fb6a873a` replayed the same effect, cue and installed patch with its paired Afterglow `c1e1e216f964`. All six arms used accepted agent-sourced launches and 160 samples at 25 ms spacing, with output directed to memory. Bright rises are upward crossings of DMX byte 127 in a rolling second. The rig shares are modeled full-brightness capacity for the selected heads. [Archived owner integration](https://github.com/tolgraven/tolglow/blob/c506fb6a873a9324fb58435caea46eb7df952480/src/tolglow/show/lighting.clj#L112-L128)

| Owner | Cue target | Modeled rig capacity | Guard setting | Peak bright rises/s | Guard limiting ticks |
| --- | --- | ---: | --- | ---: | ---: |
| Master | 1 RGB wash | 12.50% | Current output path | 5 | 0 |
| Master | 32 RGB pixels | 82.05% | Current output path | 5 | 0 |
| Archived #897 | 1 RGB wash | 12.50% | Off | 5 | 0 |
| Archived #897 | 1 RGB wash | 12.50% | On | 5 | 0 |
| Archived #897 | 32 RGB pixels | 82.05% | Off | 5 | 0 |
| Archived #897 | 32 RGB pixels | 82.05% | On | 3 | 132 |

Master and the archive with the guard off matched at every sampled pulse and bystander byte. The archive with the guard on preserved all small-target samples. On the mapped strip it reduced 50 sampled high values from 255 to 24 and emitted one `:lighting/flash-guard` event with `:reason :flash-guard` and `[:luminance]`. The sampled ambient blue bystander was byte-identical between both large-target archive runs.

#884’s open acceptance requires the #836 owner guard on current master and the XR8 hardware-strobe conversion. On the tested master, the owner applies output response and the lighting budget before activity scoring. [Master output path](https://github.com/tolgraven/tolglow/blob/4c99f6e94e52e42f12c8c833dc4b9559b20469eb/src/tolglow/show/lighting.clj#L94-L104) · [#836](https://github.com/tolgraven/tolglow/issues/836) · [#884](https://github.com/tolgraven/tolglow/issues/884)

Run the capture from this directory with Leiningen 2.13.1 and JDK 21. Both local repositories must contain the pinned commits in `run-capture.sh`. The script archives them into scratch directories, uses offline Leiningen, and writes the portable candidate and sampled DMX observations next to the script.

```bash
TOLGLOW_GRAPH_ROOT=/path/to/tolglow \
AFTERGLOW_GRAPH_ROOT=/path/to/afterglow \
bash run-capture.sh
```

Use `TOLGLOW_LEIN` to select an alternate Leiningen launcher or `TOLGLOW_CAPTURE_TMPDIR` to select the scratch directory. `archive-packet-rows.edn` contains the data shown in `pulse-trace.png`.
