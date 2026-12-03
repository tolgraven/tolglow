# Measured look from committed DMX

Product head `fcfe2ff1b60d1060870b21c21b4c7a8d543adca5`, paired Afterglow
`b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. The snapshot tests and browser
host use a synthetic rig and an in-memory sink.

Focused JVM verification on Linux OpenJDK 21.0.13 passed 74 tests and 1,681
assertions. The lane checks the measured look, calibrated capacity, lighting
activity and observation paging and wire format together.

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

The shell wrappers preserve the paths used in the workspace. For a local
rerun, point them at the product worktree, the paired Afterglow graph and the
matching optimized Studio assets.
