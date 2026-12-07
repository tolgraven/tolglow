# Profiling the shared lighting controls

The mixed-rig workload animates 2,048 RGBW pixels and aims 64 moving heads in 3D. It enables a wattage and source-count budget, beat-based attack and release, and visual activity scoring together. The capture sink encodes the Art-Net packets. The benchmark checks emitted watts, active sources, moving-head aim, and effect health.

Run it from the Tolglow project with the paired Afterglow checkout.

```sh
lein with-profile +benchmark run -m tolglow.bench-performance-controls
```

The default is 180 warmup frames and 240 measured frames with two render workers. A 40 Hz show has 25 ms for a frame. Wall time measures a full, unpaced software tick. Owner and worker CPU are measured separately because workers can overlap. The artifact also records allocations, garbage collection, and the number of ticks over 25 ms. Master and pull-request performance runs publish it as `performance-controls.edn`. [Performance workflow](../../.github/workflows/performance.yml)

Recorded results: [#1242](https://github.com/tolgraven/tolglow/issues/1242). Post new runs there as comments.

## Isolate a stage

- For cached matching on a 2,048-pixel static tint, run `lein run -m tolglow.bench-group-feedback 2048 50 global`. This compares matched output with the same settled look without feedback and checks packet equality. [Group feedback](group-feedback.md)
- For two continuous alpha sweeps across three overlapping effects on 2,048 RGBW pixels, run `lein with-profile +benchmark run -m tolglow.bench-activity-opacity`. Sharing the per-source calculation for identical layer membership reduced median scoring CPU from 19.53 to 2.23 ms and p95 from 27.83 to 4.20 ms (60 warmup, 120 measured). This isolates activity attribution and checks contributions while lower layers show through. The hosted artifact is `activity-opacity.edn`.
- For the allocator alone, run `lein with-profile +benchmark run -m tolglow.perf.lighting-budget`. It alternates packed RGBW frames and checks post-allocation watts and active counts on every frame.

[Operating the lighting controls](../group-lighting-scenes.md) · [Complete profiling guide](../performance-profiling.md)

## Musical conductor and spatial HDR

Run `lein with-profile +benchmark run -m tolglow.bench-autopilot`. The default show contains 2,048 animated RGBW strip pixels and 64 moving heads. It plays three passes with the same authored effects and clock. The passes progressively enable HDR, then a half-beat conductor. Each pass warms up for 100 frames and measures another 160. The final report separates ordinary frames from decision frames and includes wall percentiles, owner and worker allocations, and the number exceeding 25 ms. The master performance workflow archives the report under `autopilot.edn`.

Each pass captures 4,680 ArtDMX packets over 18 universes. Packet comparisons, fixture visibility queries and timing summaries run outside the measured tick. Two isolated probe pixels check that the authored red source whitens and that its explicitly black neighbor receives the halo. The conductor lane records how many selected sources really emitted and the two measured one-bar means. No physical DMX interface is involved.
