# Compound cues on 64 moving heads

The benchmark drives 64 RGBW moving heads across universes with two workers.
Twenty-four live effects animate their aim in 3D and write color, white,
dimmer, focus and zoom. Eight lower-priority cues continue to run in all three
cases. Compare these complete show frames using the paired Afterglow checkout.

```sh
AFTERGLOW_ROOT=../afterglow lein with-profile +benchmark run -m tolglow.perf.compound-layers
```

The first case launches all cues individually. The second puts the upper
sixteen cues into a single opaque macro. The third lowers the macro’s opacity
to 0.65 and sets the last eight members to 0.7 opacity. Those members translate
their target by `[0.35 0.15 -0.75]` meters and rotate hue by a sixth of a turn.
The benchmark interleaves the three cases, checks that the opaque macro matches
the individual cues byte-for-byte on every frame, and checks that the transforms
change the resulting frame. The sink encodes ArtDMX packets in memory.

The optional positional arguments select warmup and measured frames per case.
Defaults are 80 and 200. Elapsed time includes each complete `show/tick!`.
Allocation counts include the frame owner and the effect workers. The master
performance workflow retains the EDN report, including both repository revisions,
CPU, JVM and heap size, as `compound-layers.edn`.

Recorded results: [#1236](https://github.com/tolgraven/tolglow/issues/1236). Post new runs there as comments.
