# Compute peer preparation and output isolation

Tolglow `8199df4bba6ff0ec1941ce9fd583f10d5915629c` and the workflow-pinned Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6` ran locally on Temurin `17.0.21.1+2`. The show used Jetty on an OS-assigned loopback port and an in-memory lighting sink. The Java process used headless mode, an isolated user directory, two active processors and a 1,450 MB heap.

The GIF shows successive observations from the local replay. Its hold times are for readability. The original hosted log records a readiness timeout after welcome, with no phase data. The rerun passed. The two local probes establish that a render budget can expire before preparation and that decoding the first partial callback can fail. The historical trigger remains unresolved. [Original job](https://github.com/tolgraven/tolglow/actions/runs/47175438654/job/144503880065) · [Passing rerun](https://github.com/tolgraven/tolglow/actions/runs/47175438654/job/144514492960)

## Replay

Run from the tested Tolglow source with `AFTERGLOW_ROOT` pointing to the workflow-pinned fork. Use the same `probe.clj` in this folder.

```sh
classpath=$(lein -o classpath)
java -Djava.awt.headless=true -cp "$classpath" clojure.main /path/to/probe.clj green admission-red fragment-red
```

The green case executes the checked-in test and then both complete test namespaces. The lighting digest covers the complete packet records compared by the test, including frame and sink IDs, sample and send times, command admission and universe bytes. The `admission-red` probe receives and drops the client's ready acknowledgment at the Ring WebSocket boundary. The `fragment-red` probe restores the original behavior of decoding on the first `onText` callback while holding the final fragment back. Both probes intentionally trip the shared ten-second guard. The complete local output is in `probe.log`.

| Observation | Result |
| --- | --- |
| Focused green test | 1 test, 16 assertions |
| Output isolation and worker namespaces | 17 tests, 271 assertions |
| Lighting capture | Frames 1–48, 24,576 bytes on each side, identical complete records |
| Fragmented prepare | Two text callbacks, 935 characters, one ready for the same program, one expired run still allocated |
| Ready dropped at receiver | A complete prepare and the ready ID appear in the client trace. The same program remains in `:preparing`. |
| Old per-callback decode | Only welcome and the one-character partial prepare are recorded. The peer records a decode error and sends zero ready replies. |

Both packet record SHA-256 digests are `f0fd8fc9d6f33bae325c80605e974ec9e1056aaf800c016efc9ccfb20033a789`.
