# A query-only WebSocket during a blocked sample

The diagrams follow packets received by two clients. An early removal reaches the query-only client at frame five. It receives fresh frame-eight values when the sampler finishes. The other client receives full show frames throughout.

![Frames and subscription updates in the early schedule](packet-trace.gif)

![Two possible delivery orders](packet-trace.png)

## Reproduce the blocked-sampler packet order

Use Java 21 and Leiningen 2.13.1 or later. Pair the Tolglow checkout with Afterglow at `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. The replay works from Tolglow master `e2fd3850167c3a1f65d58f094d48851a43c03103` and the test fix `dfd1e74004653d114148179e04fce05aec28c8cd`. Run from the Tolglow checkout and point to the downloaded replay files.

```bash
export AFTERGLOW_ROOT=/absolute/path/to/afterglow
tolglow_classpath="$(lein classpath)"
java -Djava.awt.headless=true -cp "$tolglow_classpath" clojure.main /absolute/path/to/replay.clj
```

The early schedule waits for the server to accept the ten-query baseline at frame 5 before publishing frames 6 through 8. The late schedule waits for the spectator to apply frame 8 before sending the same query removal. The original predicate times out in the early schedule and matches in the late schedule. The membership check succeeds in both. Each schedule waits for the ten kept samples from frame 8 after release, closes both removed leases, and waits for the sampler threads to stop.

To reproduce the failure inside the original test body, run this against the master revision above. The helper waits until the packet that removes the two queries is already queued before it returns from the drop request. The script expects one error at the original frame-8 predicate and exits successfully if it sees that outcome.

```bash
java -Djava.awt.headless=true -cp "$tolglow_classpath" clojure.main /absolute/path/to/exact-test-early.clj
```

Validate the fixed test namespace from the fix commit.

```bash
lein test tolglow.studio.state-stream-test
```

[Replay script](./replay.clj) · [Original test replay script](./exact-test-early.clj) · [Final packet trace](./fixed-trace.log) · [Final JVM namespace log](./fixed-state-stream.log)
