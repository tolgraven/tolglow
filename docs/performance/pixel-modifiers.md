# Colour modifiers on 2,048 pixels

A colour modifier is a native layer member that rewrites the colour beneath
it. Examples are the keyhole bloom, the colour guard, the shading bloom and
the darkening sparkle. Afterglow composes eligible colour modifiers from typed
colour columns into an owned typed batch. The original compact implementation
merged in Afterglow #175.
[Afterglow's native layer notes](https://github.com/tolgraven/afterglow/blob/84335e5c9fc19413896fb8ba0b2ec79a3e53338b/doc/architecture/native-layers.md#typed-colour-layers)

```sh
AFTERGLOW_ROOT=../afterglow lein with-profile +benchmark run -m tolglow.perf.pixel-modifiers [warmup samples [pixels]]
```

The default run uses 100 warmup and 300 measured ticks, with 2,048 RGB pixels
and one white-only head. Supply positive warmup and sample counts together.
The optional pixel count must be between 128, which supplies two full rows of
the grid, and 5,570,390, which leaves one Art-Net universe for the white head.
Each case starts with the same moving positional RGB wash at priority 10 and
a white level of 0.4. The modifiers target the entire rig.

| Case | Modifier |
| --- | --- |
| `:multiply` | Keyhole bloom: the colour beneath multiplied by a bloom-band mask |
| `:rotate-hue` | A sixth of a hue turn with no colour output of its own |
| `:color-grade` | Shading bloom: `:color-grade` with coefficients from the bloom band |
| `:color-guard` | Colour guard with a restricted palette |
| `:guard-sparkle` | The colour guard at 50 and the darkening sparkle (`:color-grade` from a seeded hash) at 60 |
| `:multiply-translucent` | The keyhole launched at instance opacity 0.6, so it mixes over the wash |
| `:color-guard-hdr` | The colour guard over the same wash with HDR on, against `:wash-hdr` |

The guard, shading bloom and sparkle use the expressions from the #920
post-effects. Each case runs an independent show runtime with two effect
workers and an in-memory ArtDMX sink. The cases are interleaved tick by tick.
Every warmup and measured tick must send one fresh capture covering all
patched universes, each with a complete 512-byte DMX payload. The white-only
head must send 102 in its DMX slot. Each modifier must change a patched RGB
slot relative to its wash. The guard-and-sparkle case must also change a
patched RGB slot relative to the guard alone.

The `-general` lanes repeat each modifier case with the runtime option
`:typed-layers? false`. That option composes every native layer on
Afterglow's general path, and those lanes must send the same packets as the
typed lanes on every frame. The benchmark checks Afterglow's composition
metadata to verify the path each modifier lane took. On companion revisions
without typed composition, both lanes exercise the general path.
`:typed-path?` records availability, `:composition` counts measured
frames by path, and `:capture` reports the verified ticks per lane and
patched universes. The timer measures a complete `show/tick!` with effect
evaluation, composition and ArtDMX encoding. Packet validation and
cross-lane comparisons run after each timed tick. Allocation counts the
frame owner and the effect workers.

Recorded results: [#1245](https://github.com/tolgraven/tolglow/issues/1245). Post new runs there as comments.

## Limits

The default `:batch? true` runtime can compose typed colour batches.
The rich runtime (`:batch? false`) can also use typed composition for
eligible colour assignment rows from a single member. The host acceptance
test compares compact and rich ArtDMX against the general path on every
frame, and checks fixture values and target order in rich mode.
Member writes to attributes other than `:color`, multi-member groups,
dynamic `:targets :previous` and transforms of other attributes use the
general path. Frame metadata reports typed composition or the fallback reason.
[Host acceptance test](../../test/tolglow/typed_layers_host_test.clj)

The measurements exclude Studio and preview projection, and network or
device output. The 25 ms counts describe measured owner tick durations.
