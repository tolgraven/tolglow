# Studio query isolation qualification

Tolglow master `f5302c65795188c37baa59774fed0ac479b42783` was paired with its workflow-pinned Afterglow `0258712873bd04bc8aeced2a44b0ad29095fee27`. The run used Debian OpenJDK `21.0.13+9-1-deb13u2`, Leiningen `2.13.1`, and Jetty `12.1.14` on `127.0.0.1` with an ephemeral port. The paired source trees and build files were staged in `/dev/shm`.

## Reproduce

Check out those exact revisions in sibling `tolglow` and `afterglow` directories. From `tolglow`, run the existing tests and the attached probe with the Leiningen classpath. The probe reuses the repository’s Transit patch and ACK test helper with two actual JDK WebSockets. The optional argument is the number of warm and cold pairs to run.

```sh
lein test tolglow.studio.state-stream-test
lein test :only tolglow.studio.output-isolation-test/a-blocked-remote-query-leaves-output-untouched
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main /path/to/probe.clj 10
```

[Probe source](probe.clj) · [Wire observations](wire.edn) · [Test summary](tests.txt)

## What the clients received

Both clients applied and acknowledged every view they received. While frame 1's slow sampler waited for release, the spectator received frames 1–3. The holder received the same frame numbers, the current independent field and fast query, and one of these slow results.

| Slow lease | Result while blocked | Slow sample calls after recovery |
| --- | --- | --- |
| Warm, with a completed frame 0 sample | `{:value 0 :stale {:reason :late :frame-number 0}}` | `[0 1 3]` |
| Cold, with no completed sample | `{:error :unavailable :stale {:reason :late}}` | `[1 3]` |

Each blocked lease reported one active sample, one late sample and two skipped frames. Each recovered to `{:value 3}` after release, and its status cleared the stale marker. Shutdown detached and closed the slow lease once, left zero active or allocated sampler workers and zero closing leases, sent WebSocket close code `1001` to both clients, and stopped the Jetty instance.

The repository suite also covers the eight-worker global limit, four `:busy` replies with no completed data, immediate detach with deferred close after a reader drops a blocked lease, the per-surface limit, grouped sequencing, and the same lease's recovery after three on-time samples. These are the paths introduced by #925 and exercised by the corrections in #968, #987, #995 and #1006. [Repository test source](https://github.com/tolgraven/tolglow/blob/f5302c65795188c37baa59774fed0ac479b42783/test/tolglow/studio/state_stream_test.clj#L1504)

The delivery worker still allows a first pass to wait up to the configured 50 ms for pending samples. A sampler that never returns can retain its bounded worker slot and defer its lease close. The probe releases the held callback to verify actual teardown. The output test uses an in-memory capture sink. [State-stream contract](https://github.com/tolgraven/tolglow/blob/f5302c65795188c37baa59774fed0ac479b42783/docs/state-stream.md#query-sampling)

## Exact master recheck

Master advanced through [#1041](https://github.com/tolgraven/tolglow/pull/1041) during the initial run. The merge changed rehearsal signal tracks. The Studio implementation, Studio regression tests, dependency manifest and paired pin were byte-identical across the two master revisions. At the newer master `6f8342973b28aa8f3b33e015154ccbd8be52eb8c`, the warm/cold probe and all six focused regressions passed with the same Afterglow pin. [Exact-head wire observations](head-wire.edn) · [Test summary](tests.txt)
