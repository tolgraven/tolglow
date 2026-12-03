# Late audio shape ownership and retained-run restart

The independent reviewer injected PCM through the real capture and shape workers on Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`. To reproduce, check out a tested Tolglow revision and its companion Afterglow. From the Tolglow checkout, run `AFTERGLOW_ROOT=/path/to/afterglow lein with-profile +test run -m clojure.main /path/to/restart_probe.clj` on JDK 21. The probe prints three cases.

- A worker that finishes a queued window after an active capture has been rebound to a restarted owner. The earlier owner’s result leaves the mailbox empty.
- An EOF drain that reaches its timeout. A newer capture publishes a window after the full → bass → full round trip, the old worker is released, and the fresh generation 3 sequence 1 still commits.
- A retained capture that already committed sequence 1 before restart. The worker finishes the retired sequence 2 and a new window. The owner fences sequence 2 and admits sequence 3 from beats 3–4. The injected source opened once.

`original.log` preserves the independent failure on `e73decbeb` and its base. `first-correction.log` shows the remaining sequence reset on `a99c62c2`. `independent-correction.log` records all three cases passing on `c5172883`. The published head `d3b6bfe024e8bb93753a796ccafa6141da8553ba` has the same `src`, `dev`, `resources` and `project.clj` as that tested correction. The only change is the logical time in the new regression fixture.
