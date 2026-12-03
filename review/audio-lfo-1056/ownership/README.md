# Late audio shape ownership and retained-run restart

The independent reviewer injected PCM through the real capture and shape workers on Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`. To reproduce, check out a tested Tolglow revision and its companion Afterglow. From the Tolglow checkout, run `AFTERGLOW_ROOT=/path/to/afterglow lein with-profile +test run -m clojure.main /path/to/restart_probe.clj` on JDK 21. The probe prints three cases.

- A worker that finishes a queued window after an active capture has been rebound to a restarted owner. The earlier owner’s result leaves the mailbox empty.
- An EOF drain that reaches its timeout. A newer capture publishes a window after the full → bass → full round trip, the old worker is released, and the fresh generation 3 sequence 1 still commits.
- A retained capture that already committed sequence 1 before restart. The worker finishes the retired sequence 2 and a new window. The owner fences sequence 2 and admits sequence 3 from beats 3–4. The injected source opened once.

`original.log` preserves the independent failure on `e73decbeb` and its base. `first-correction.log` shows the remaining sequence reset on `a99c62c2`. `independent-correction.log` records all three cases passing on `c5172883`. The final PR head `825178fd4d3c9785b63a9708bf3ef898bd360d07` has the same `src`, `dev`, `resources` and `project.clj` as that tested correction. Later commits adjust the regression fixtures.

The focused run on exact head `825178fd` passed 87 tests and 970 assertions, with definition spacing checked across 897 files. The combined run applied merged #1060 `d7fec603` from master `d2899766` in a scratch checkout and passed 56 tests and 614 assertions. Both used the same Afterglow revision and OpenJDK 21.0.13. The full command scopes and receipts are in `focused-final.log` and `combined-final.log`.

To reproduce the combined lane, use a scratch checkout of `825178fd`, apply the exact `d7fec603` change with `git show --format= --binary d7fec603 | git apply`, and copy `capture_overflow_independent_test.clj` into `test/tolglow/audio/`. Run `lein test tolglow.audio.capture-overflow-independent-test tolglow.audio.capture-test tolglow.audio-lfo-test tolglow.audio.shape-test` with the same Afterglow checkout.
