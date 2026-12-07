# Grouping independent effect work

Recorded results: [#1240](https://github.com/tolgraven/tolglow/issues/1240). Post new runs there as comments.

## What can run together

Afterglow already evaluates separate instances on bounded workers. Both see
the same immutable frame. The coordinator restores priority and launch order,
commits each effect’s own state, and resolves native lighting layers. Grouping
work changes the number of executor tasks and how long each worker stays busy.

The offline planner describes a write by fixture ID and lighting attribute.
Two washes on the same pixel conflict. A wash and a dimmer on that pixel can
share a phase if their calculations only read the frame snapshot. Multiple
readers of the same beat can also share a phase. A writer waits for earlier
readers and writers of its field. Unknown callbacks, previous-layer reads,
dynamic target selection and a hot-reload candidate fence both sides of their
own job. The planner only trusts the known effect ID and revision in this
benchmark. It retains the indices of reusable groups while their instance
signature remains stable. It takes new state from the current frame every time.

Each phase divides its jobs across the two workers. An early large chunk can
leave its sibling idle. A work item is still evaluated by the standard
Afterglow runtime with the same fault isolation. The production registry does
not have to trust a new declaration about arbitrary user code.

## Workload and oracle

The rig has 1,024 RGBW pixels and 128 moving heads over 11 universes. Thirty-two
washes calculate color on groups of 32 pixels, while 16 effects aim groups of
eight moving heads at beat-driven world-space positions. The mixed scene adds
a dimmer on the first stripe, an overlapping color wash, a transform reading
the previous layer, and a deliberately faulty effect. Each run changes the
master, ends the first wash and relaunches it. This invalidates the dispatch
plan and exercises the real command path.

Three otherwise-identical shows run in rotating order at each logical 40 Hz
sample. Every frame checks all ArtDMX bytes, instance IDs, phases, native
parameters, private state and clocks, effect intents and the ordered observer
events against serial evaluation. Fault provenance and stack frames identify
the Java worker that caught the deliberate failure and are excluded from the
cross-executor comparison. The mixed show quarantines it once. The other
effects and commands continue.

After 32 warmup frames, each mode renders 80 measured frames. Whole-frame
wall time includes command drain, worker evaluation, joining, packing and
the ArtDMX capture sink. Worker-stage wall time covers the executor mapping.
CPU sums the owner and live effect-worker threads. Percentiles are nearest
rank. The benchmark does its oracle checks after the measured frame.

```sh
AFTERGLOW_ROOT=../afterglow lein run -m tolglow.perf.independent-effects \
  /tmp/independent-effects.edn 32 80
```
