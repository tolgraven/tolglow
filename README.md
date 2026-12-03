# Measured look from committed DMX

Product head `858e81230f4276030e7d8f8abd095f6c1a7518c2`, paired Afterglow
`b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. The snapshot tests and browser
host use a synthetic rig and an in-memory sink.

Focused JVM verification on Linux OpenJDK 21.0.13 passed 75 tests and 1,695
assertions. The lane checks the measured look, calibrated capacity, lighting
activity and observation paging and wire format together. A rig edit
moves a lamp from universe 1 to universe 2 in the same cycle that an
injected engine error leaves the old packet in place. The REPL, Ring
snapshot and group page yield an unavailable look until the next cycle
commits bytes for universe 2.

```sh
AFTERGLOW_ROOT=/path/to/paired-afterglow lein test \
  tolglow.show.look-test tolglow.lighting-capacity-test \
  tolglow.lighting-activity-test tolglow.agent-observation-test
```

[Packet and look digests](seeded-take-digests.json) records nine samples of
the same seed in three executions with one, one and two effect workers.
Both digests match at every corresponding frame. The fixtures are two moving
heads, one PAR and 140 strip pixels with a shared dimmer.

The unchanged optimized Studio frontend from master `32bf838d1a07` was served
by the product head on loopback. Chromium selected the **look** snapshot
section in Debug and checked the displayed JSON and server JSON against
`(show/look runtime)` at the same frame. The readouts changed from frame 6 to
frame 7. The mover aim went from `[0.345, 0, -0.617]` to
`[-0.267, 0, -0.655]`. Both readouts count 140 strip pixels.
[Frame 6](look-frame-first.png) · [Frame 7](look-frame-next.png) · [Browser values](browser-look.json)

## Mixed rig cost

The healthy packet projection ran against the mixed-rig benchmark corpus
on OpenJDK 21.0.13+9 with two effect workers and two logical processors
available to the JVM. The 18-universe patch had 2,048 pixels, 64 moving
heads, 48 PARs and 48 dimmers. Each run used 26 cues, 96 warmup cycles and
240 virtual-clock owner ticks in scheduled 25 ms wall-clock slots.

| Execution order | Look reads | Owner p95 | Reader p95 | 25 ms slot misses |
| --- | ---: | ---: | ---: | ---: |
| Without a reader | 0 | 29.8 ms | | 60 |
| With a reader | 234 | 32.9 ms | 30.9 ms | 72 |
| With a reader | 235 | 24.4 ms | 28.5 ms | 37 |
| Without a reader | 0 | 25.8 ms | | 38 |

The reader ran on its own thread and took the latest committed frame.
The runs varied on the shared machine. Measurements cover the warmed
projection and frame owner with an in-memory sink. First-time preparation,
encoding, the browser and device scheduling fall outside this timing.
[Raw output](mixed-rig-perf.log) · [Benchmark script](look-perf.clj)

The shell wrappers preserve the paths used in the workspace. For a local
rerun, point them at the product worktree, the paired Afterglow graph and the
matching optimized Studio assets.
