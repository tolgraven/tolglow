# Can the producer fill a slot passed over by its lead calculation?

This offline comparison uses the **3 December 2026** archive of Tolglow `53cedcb97cd3788ac2a018206875a45f604e67ac` and Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. The workload was 2,048 RGBW pixels, 64 moving heads and 18 ArtDMX universes captured in memory at 40 Hz on Linux with Java 21 C1. It focuses on the 132 lead omissions in the stage + JFR arm. All 526 omissions of the same kind across the four runs are in `headroom.csv`. [Prior slot audit and raw clock projection](https://github.com/tolgraven/tolglow/tree/a5b182d19fd036d69f0bf696e71e942e16893b90) · [Original captures](https://github.com/tolgraven/tolglow/tree/d2cb16c482e002fde9181e8367075562274411e4)

## Three ways to examine a gap

1. **Insert a render while preserving the following ticket.** From the prior recorded finish, allow immediate worker reuse. Stop at the earlier of the skipped deadline and the following ticket's recorded start. This gives an optimistic budget. It omits task setup and starts no earlier than the prior ticket's finish. The recorded start can be later than the planned start. An inserted evaluation would also need to preserve state and input ordering; fitting the clock alone would be insufficient.
2. **Choose a new earlier ticket in place of the following one.** Allow it to start immediately at the prior finish and borrow the following recorded start-to-ready duration as a workload proxy. The earlier ticket would evaluate for a different target and sample a different input snapshot. A fit in this column only says the borrowed duration fits the arithmetic.
3. **Evaluate two new tickets serially.** For rows passing the second calculation, borrow the observed start-to-finish duration for the earlier one and the observed start-to-ready duration for the later one. Start the second as soon as the first finishes. The later ticket can move earlier or later than its recorded start in this calculation. The calculation grants zero scheduling delay or extra observer overhead beyond the recorded first finish. Slots in the same predecessor-to-successor gap are alternative choices for the first target.

| Capture | Lead omissions | Largest insertion budget keeping the next recorded start | Fastest measured render to ready | Insertion even at that fastest observed duration | Earlier replacements that fit the borrowed cost | Distinct gaps where two same-cost serial renders fit |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Default | 131 | 24.755 ms | 36.572 ms | 0 | 8 | 1 |
| Producer stages | 128 | 24.719 ms | 33.910 ms | 0 | 10 | 0 |
| Stage repeat | 135 | 24.352 ms | 37.169 ms | 0 | 14 | 3 |
| Producer stages + JFR | 132 | 25.078 ms | 34.491 ms | 0 | 10 | 0 |

Every following source counted in the replacement column was actually delivered as current at its original target. In the JFR arm, the insertion budget was 12.953 ms at the median. Holding the following *planned* start instead of the recorded start capped the insertion budget at 24.990 ms. These comparisons use measured sample durations, which do not bound every possible workload.

**JFR slots 394 and 395 show the closest serial case.** The previous producer finished 44.407 ms before slot 394. Slot 395 retained 34.491 ms from start to ready and another 0.685 ms to finish. Copying that elapsed cost into two serial renders starting immediately would make slot 395 ready 0.259 ms late. Dropping just the first render's observed finish interval would make the numbers fit by 0.426 ms. The arithmetic is sensitive to bookkeeping at that margin, before considering the newly selected target, input snapshot or worker wake.

The default arm has a nominal serial fit of only 0.103 ms at 207→208. The stage repeat has larger arithmetic margins at gaps 244→249 and 301→306, plus a 0.746 ms margin at 372→375. Those are reproducible candidates for workload comparison, with no measured production result for a rescheduled pair. They depend on rerendering at a new show time, starting immediately and taking the borrowed cost twice. Repeated physical slots within one gap cannot all claim the same interval.

## A ready future frame still belongs to its own slot

The stage repeat supplies five real cases. Slots 247, 248, 305, 320 and 374 held output after a later producer had already stamped readiness. For example, target 249 was ready at 6591.505 ms. Slot 248 was due at 6616.651 ms and still held source 232. The publisher first used 249 at its own target. The observed future frames make an informative contrast with render cost in the primary JFR arm: readiness by an earlier deadline cannot change the target of an existing completion.

Tolglow takes the latest inputs when the render actually starts and advances the show clock to the ticket's output time. Afterglow stamps that physical deadline into the completion token. Direct presentation admits a source only at its own target and rejects late completions. The scheduler holds the previous source until an eligible packet arrives and skips expired slots. Reusing a later frame at an earlier time would change which show time and input snapshot the output represents. An extra render also advances show state before the preserved ticket. These are conditions on a scheduler change, even when a timing estimate fits. [Tolglow input and time capture](https://github.com/tolgraven/tolglow/blob/53cedcb97cd3788ac2a018206875a45f604e67ac/src/tolglow/show.clj#L3536-L3551) · [Completion identity](https://github.com/tolgraven/afterglow/blob/b191f62a1a4f48bf97af9c85d461fa2254aa32e6/src/afterglow/output/scheduler.clj#L62-L81) · [Deadline admission and expiry](https://github.com/tolgraven/afterglow/blob/b191f62a1a4f48bf97af9c85d461fa2254aa32e6/src/afterglow/output/scheduler.clj#L112-L137) · [Presentation's timestamp selection](https://github.com/tolgraven/afterglow/blob/b191f62a1a4f48bf97af9c85d461fa2254aa32e6/src/afterglow/render/presentation.clj#L262-L279)

The existing scheduler and timeline tests plus `contract-test.clj` passed 30 tests and 202 assertions. The added injected-clock test completes a future ticket before an omitted slot, checks the older physical bytes through the gap, then verifies the future source at its own deadline. An expired later result cannot catch up. The three production files defining these contracts were byte-identical between the tested Afterglow pin and master `36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924` at this check. [Existing early/late and scheduled no-catch-up tests](https://github.com/tolgraven/afterglow/blob/b191f62a1a4f48bf97af9c85d461fa2254aa32e6/test/afterglow/output/scheduler_test.clj#L290-L359)

The evidence supports preserving the current scheduler for this case. The measured JFR workload offers no supported insertion while keeping the following start, and the arithmetic for changing tickets gives no demonstrated increase in current frames. The separate stages have to become faster, or a new pre-start targeting policy would need to demonstrate input freshness and earlier-target/later-target parity on its own replay. No production changes or new benchmark runs were made.

## Replay the arithmetic

Use the `capture-timestamps.json` published with the prior slot audit. Its SHA-256 is `0b9bdb2e03b925f82572e4e94681bdf65e63a5e3556301716f3bfb1cd86acb02`. The script needs the Python standard library. `contract-test.clj` runs with the pinned Afterglow test classpath under `clojure.main`.

```sh
mkdir -p headroom-replay
python3 headroom.py capture-timestamps.json headroom-replay
cmp headroom.csv headroom-replay/headroom.csv
cmp results.json headroom-replay/results.json
```
