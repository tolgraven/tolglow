# Tolglow #929 media

## Historical M4 Pro timing chart

`pixel-modifiers-m4-pro.png` plots the complete `show/tick!` medians from the final `:after` run on 28 November 2026. Each point comes from `:results` → lane → `:ms` → `:p50`. Each pair shares the same run and took 300 measured ticks after 100 warmup ticks on a shared Apple M4 Pro. The dashed line marks 25 ms per complete tick. The benchmark acceptance criterion was 5 ms added median over the corresponding wash.

The timing run used Tolglow `f58f95fe`, Afterglow `1afe5dd2`, OpenJDK 25.0.2, two effect workers, 2,048 RGB pixels, and an in-memory ArtDMX sink. The chart inputs and plotting script are `historical-medians.json` and `plot.py`. [Archived EDN](https://github.com/tolgraven/tolglow/blob/e7b4dc56c3f71e608f47fcbc1c42bcc8e3f47e7e/docs/benchmarks/2026-11-28-pixel-modifiers.edn) · [Benchmark follow-up](https://github.com/tolgraven/tolglow/pull/929#issuecomment-7236963979)

Suggested alt text. Paired median show tick times for seven colour modifiers on 2,048 pixels. Typed composition takes 1.06–1.87 ms and forced general composition takes 26.73–64.62 ms. The dashed line marks 25 ms.

## Current Linux ArtDMX replay

`pixel-keyhole-artdmx.gif` and `pixel-keyhole-artdmx.png` show the wash beside the wash with the keyhole modifier. The animated PNG retains the exact capture colours. The GIF uses per-frame palette quantisation. Both show each patch slot as a solid square with nearest-neighbour scaling and contain 24 captured frames 100 ms apart in show time. The 64 by 32 grid places the lowest fixture row at the bottom.

The capture uses the benchmark's fixture, case definitions, show construction and in-memory ArtDMX sink at Tolglow `fc31d2801f37a1a316a5db8f6d91b86059514a34` and Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. Three runtimes tick 93 times at fixed 25 ms show-time intervals. The script validates complete current packets for universes 1–14, checks the white-only fixture at DMX 102, and checks that the keyhole changes the wash RGB on every tick. The typed and forced-general keyhole packets match byte for byte on every tick. The replay visualises the RGB slots from every fourth tick, beginning at 25 ms. All output stays in memory.

`packet-rgb.bin` contains the sampled RGB bytes in patch order with the wash payload followed by the keyhole payload for each frame. `packet-capture.edn` records the commits and per-frame packet SHA-256 digests. `capture.clj` runs the fixture, and `render-capture.py` draws and verifies the animations.

Suggested alt text. A 64-by-32 RGB pixel grid shows the animated wash on the left. The same wash on the right is darkened outside a moving keyhole bloom band.
