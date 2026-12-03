# Studio unsubscribe and frame delivery

The timestamps in `result.json` came from the real Jetty fixture, an owned loopback Java WebSocket and the production state stream. The probe delayed processing the empty query set by 600 ms and selected a 10 Hz stream for both comparison arms. It then exercised the updated test at ordinary settings. All times are monotonic milliseconds relative to the beginning of each run. The PNG and GIF align both runs at the time the unsubscribe arrived at the server. They show the measured sequence.

Use a clean Tolglow checkout at `d289976648c90515ef3bf44486e11a18a0f62f31` with its paired Afterglow at `7cb560a92686aab8e034f15b3aa77c69efe76ddf`. Fetch the PR branch into that repo. With Java 21 and Leiningen, from the Tolglow checkout:

```sh
git show 6a5ff3a440d97d69a0b649009de7d80fd4e47d8a:test/tolglow/studio/state_stream_test.clj > /tmp/1063-updated.clj
java -cp "$(lein classpath)" clojure.main /path/to/evidence/observe.clj /tmp/1063-updated.clj /tmp/1063-result.json
```

The probe expects the original test to fail under the controlled interleaving and both updated cases to pass. The original, uninstrumented failure on the shared Linux host had one failed assertion. The controlled original run recorded three failed assertions because teardown state was also inspected before the server applied the unsubscribe.
