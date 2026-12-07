# Fixture-group feedback performance

Group feedback reads the committed bytes of its selected fixtures. A cached
reading remains valid only while the patch, group membership and all affected
universe bytes match. A changed fine byte forces a new measurement. Groups on
unrelated universes can retain their last reading. A steady target preserves the
model and instance identity. The controller still observes changed target
variables and operator settings on each frame.

Reproduce the software comparison from the project root.

```sh
lein run -m tolglow.bench-group-feedback 2048 60
```

Recorded results: [#1239](https://github.com/tolgraven/tolglow/issues/1239). Post new runs there as comments.
