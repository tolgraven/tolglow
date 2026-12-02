# Concert stem event delivery

Tolglow `a88f0132c3d1064d7d27c1ad1f48a33576d10a32`, Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`, OpenJDK 21. The source uses the normal rehearsal stem callbacks. The replay delivers the resulting signal bundle through the same callbacks. Both run headlessly with captured output.

Three 512-frame pairs matched all visible records, despite recording 533 versus 536, 531 versus 528, and 534 versus 525 owner ticks. In every leg the owner accepted, drained and admitted 207 onsets, including 128 kick and 79 snare. The subscriber ran built-in cue launches, and all callback job counts were zero. The source recorder refused no models. No owner render exception appeared in these runs. [Compact traces](compact-online.edn)

The six tests that ran before the original failed concert passed all 30 assertions in a fresh JVM. The traced full concert immediately following them also matched all 512 frames, with 528 versus 534 owner ticks, 207 onsets in each leg, zero callback jobs and no render or event-dispatch errors. The earlier failures remain unattributed. [Focused-context trace](tol944-online-focused-context.edn)

| Previously divergent visible frame, zero-based | Input and admission in the first successful trace | Relative queue advanced in source / replay |
| --- | --- | --- |
| 21, beat 5.5 | Kick and snare at source beat 5, due beat 5.25 | Owner frames 34 / 36 at beat 5.5 |
| 157, beat 39.5 | Kick and snare at source beat 39, due beat 39.25 | Owner frames 175 / 175 at beat 39.5 |
| 365, beat 91.5 | Kick and snare at source beat 91, due beat 91.25 | Owner frames 385 / 386 at beat 91.5 |

[Input, subscriber IDs and owner queue snapshots](owner-windows.txt) · [Earlier receipts and bass-level trace](../full-passage/README.md)

Same-time agent ticks clustered at beats 0, 28, 60 and 92. Each group advanced the command queue without encountering a pending relative subscriber step. The variation in same-time tick count therefore had no effect on the concert's visible frames in these runs.

The separately labeled four-frame control inserts a driver tick at 125 ms. That artificial tick empties the already-admitted relative queue on owner frame 4 at beat 0.25. The ordinary driver empties the same queue on owner frame 4 at beat 0.5. The next visible frame has the same DMX digest and different instance start beats. This confirms a same-time tick can change a relative launch when a step is pending. [Artificial control](tol944-duplicate-tick-control.edn)

## Reproduce

The exact Tolglow candidate is preserved in [the Git bundle](a88-source.bundle) and [the source diff](a88-source.patch). The prerequisite is [3db0d8ba](https://github.com/tolgraven/tolglow/commit/3db0d8ba1faa77f3f7fbb4bf5413022713a25836). Fetch the bundle from a checkout that has the prerequisite.

```sh
git fetch /absolute/path/to/a88-source.bundle refs/heads/recover/944-rehearsal-backpressure
git switch --detach a88f0132c3d1064d7d27c1ad1f48a33576d10a32
```

Set `AFTERGLOW_ROOT` to the [paired Afterglow checkout](https://github.com/tolgraven/afterglow/commit/b80b3452fd36fa34712bffc4abcf3521f6c6c5ee). Run from Tolglow with the project test source on the JVM classpath.

```sh
lein trampoline run -m clojure.main /path/to/tol944-online-events.clj 3
lein trampoline run -m clojure.main /path/to/tol944-duplicate-tick-control.clj
lein trampoline run -m clojure.main /path/to/tol944-online-focused-context.clj 1
```
