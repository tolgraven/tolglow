# Concert replay held frame

The warmed #1045 integration test ran the Capability Substitution, Cue Intent, Push Staging and Signal Tracks namespaces on tree `1edde108760536689ef5058a918fae77b7f2a72e`. That is also the tree of merged Tolglow commit `4032ffe20bb37ea3258bf4402b24e9c081f2386f`. The concert recording and replay matched on 511 frames. At index 370, the recording repeated the preceding DMX digest, and the replay produced the expected next packet. All instance and light summary fields matched. The output came from the capture sink.

Fresh-process replay checks on both master and the combined tree passed seven assertions each. A repeat of the same four warmed namespaces passed 74 tests and 697 assertions. The unforced recurrence did not repeat on those runs.

`stock-deadline.clj` forces one real worker wait at the reported logical time using a latch and the executor's 500 ms deadline. It reproduced every one of the published 512 recording digests and 512 replay digests. The recording owner committed transport beat 92.75 at 46,375 ms and held the previous output at render time 46,250 ms. Playback delivered all signal rows and the recorder refused none. The take kept the timeout in its status.

Candidate `d35c487ff7d7b3dc4750a0a464bc82a13382cad9` uses the real synchronous effect mapper for logical-time rehearsal by default. `compare-deadline.clj` compares this default against explicitly requesting the timed worker mode. Its assertions compare the entire digest vectors from the public `rehearsal/run-take` entry point to the earlier observed failure and replay.

## Reproduction

Use OpenJDK 21, Leiningen and the CI-pinned Afterglow `0258712873bd04bc8aeced2a44b0ad29095fee27`. From the stock or candidate Tolglow checkout, run `AFTERGLOW_ROOT=/path/to/afterglow lein run -m clojure.main /path/to/stock-deadline.clj /path/to/published-failure-digests.edn` or substitute `compare-deadline.clj` on the candidate. The scripts use an in-memory sink and a synthetic rehearsal.

The candidate default matched the published replay on all 512 frames for both recording and replay. The explicit timed mode reproduced the sole held frame and reported `:afterglow.runtime.executor/timeout`. Both runs reported zero undelivered signal rows and zero refused recording frames. See `candidate-controlled.log` for the two results. The warmed regression ran all four original namespaces plus Rehearsal, with 84 tests and 815 assertions passing.
