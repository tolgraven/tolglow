# Two display sessions closing after a show import

The existing output-isolation test connects two simulated Push 2 displays to a real show owner. Both display writers stall during the import. The browser display session can finish closing while its display writer is still blocked. Its retirement worker decrements pending and increments retired in one atomic state update. The test originally read those counters in two separate snapshots.

`crossing.clj` makes the race reproducible. It pauses only the browser device's close callback, lets it finish after a specified snapshot is read, and records the actual state dictionaries. The test still compares all captured DMX packets and checks reconnect behavior. It uses simulated devices and an in-memory sink.

Use independent checkouts of Tolglow and Afterglow. Set `AFTERGLOW_ROOT` to an Afterglow checkout at `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`. From the Tolglow checkout, use the test classpath:

```bash
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main /path/to/crossing.clj 3
```

On master `808c904d9cb3ae1aae93e1b9d06a68ebda90fa97`, the pending count used in the assertion comes from read three. Run the same command with argument `1` on `85437bdcc1b53ea7faf32ed90334c6ca4bad7e5c`, where the assertion takes a single snapshot. To run the fixture without the timing hook, use `lein test :only tolglow.studio.output-isolation-test/blocked-display-writes-leave-output-untouched-through-an-epoch-change`.
