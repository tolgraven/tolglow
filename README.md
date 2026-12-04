# Push 3 variation replay startup

Tolglow [#547](https://github.com/tolgraven/tolglow/issues/547) records two hosted parity failures before the fixture sent any MIDI. [PR #1190](https://github.com/tolgraven/tolglow/pull/1190) added worker diagnostics. Its startup poll is still present on base `78710fc4310ec1e2d7efb15ff41032e0eaeb966e`. The local change `d4fadb2e03dfef02fb6f6a9cf84dca91aed0c0f5` uses the first complete live display transfer as the fixture's startup signal. The Java 21 replay uses the exact Afterglow CI pin `66dde0b4e195f4138329d03d5c455d1dffe2c59f`.

| Case | Pinned base | Local change |
| --- | --- | --- |
| Normal | 18 assertions passed | 18 assertions passed |
| First capture held for 2.6 seconds | First poll expired after 2,000.31 ms before a receipt | First receipt at 2,605.08 ms after capture entry. All 18 assertions passed |
| Initial capture held past startup | Worker active with one submission and zero captures | Same worker state at the 6,000.30 ms startup deadline. Zero MIDI packets |
| Initial capture throws | Worker failed and recorded the injected cause | Worker failed and recorded the injected cause. Zero MIDI packets |
| Initial USB payload write throws | | Header and payload writes attempted. Worker failed and recorded the injected payload cause. Zero MIDI packets |
| Initial USB writes succeed while the presentation receipt is withheld | All 18 assertions still passed. The fixture sent 32 MIDI packets | Startup failed after 6,002.26 ms with both writes and a capture recorded. Zero MIDI packets |

The delay tests show how the local fixture responds to a slow or failed startup. The earlier hosted jobs did not record the cause of their delay. The current test continues to run the real asynchronous display worker and Afterglow Push 3 sink with an in-memory USB backend. Only the initial presentation has a six-second wait. The later two-second projection polls, scheduled transfers, early-pad refusal, stale owner-basis refusal, and recall assertions are preserved.

## Reproduce

Check out the listed Tolglow base and candidate in separate directories along with the exact Afterglow pin. Use Java 21 and the normal Leiningen setup. Set `AFTERGLOW_ROOT` to the absolute Afterglow checkout and `REPLAY` to the absolute path of `replay.clj`. Run this in each Tolglow checkout, setting `MODE=baseline` for the base and `MODE=candidate` for the local change.

```sh
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main "$REPLAY" "$MODE"
```

The harness reports test counts, transfer time, inbound MIDI, USB write attempts, and worker state. It exits unsuccessfully if a required case diverges from the expected outcome. The stored baseline log predates the extra MIDI and payload instrumentation and includes the same 2.6-second delay, indefinitely held capture, and capture exception cases.

The independent negative control withholds the callback after successful header and payload writes. Set `baseline_test` and `candidate_test` to the absolute paths of `test/tolglow/authoring/variation_control_test.clj` from the two checkouts, and `evidence_dir` to this evidence directory. From the candidate checkout run:

```bash
java -Djava.awt.headless=true -cp "$(lein classpath):test" clojure.main "$evidence_dir/no-receipt.clj" \
  "$baseline_test" 78710fc4310ec1e2d7efb15ff41032e0eaeb966e \
  "$candidate_test" 1ee6ace404f6d743840362d5eee1636dd273cd47
```

The second revision label in `no-receipt.edn` is the Git tree of candidate commit `d4fadb2e`. The two graphics summarize the recorded test results. All USB transfers and MIDI inputs used test transports.
