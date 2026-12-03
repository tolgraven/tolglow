# Signals on a selected run take

The ordinary run capture on Tolglow `6f8342973b28` recorded the chorus wash and three resulting dimmer moves. The show model had zero signal recordings for that take. See `master-capture.log`.

Candidate `ebfe520302841f67e1d5e68bc3e7448d6cc370f1` attaches the recorded pitch and confidence to the actual `selected.1` take. The same run was captured from a starting model at beat 2 and 5,000 ms. The candidate kept the last 60 Hz pitch when the gate closed, along with confidence 0.21, so the wash dropped from 25% to 0%. A later 72 Hz sample reopened it at 32.5%.

The capture restored the full show backup on a fresh owner and passed its stored bundle to the headless rehearsal. Launch, three signal updates and end reproduced all five output digests. The control rehearsal without the bundle produced different output. The sink captured DMX bytes in memory. Audio features were injected through the real show's capture callback.

The focused tests also hold the signal writer while a one-frame queue fills. The ending frame is refused and a second run evicts the take in that same commit. The completed bundle still names the first take, reports the refusal, and excludes the 90 Hz feature that arrived after its end. Another test reuses the bounded command ID history and verifies that the attached identity stays with the first instance.

## Reproduction

Both runs use OpenJDK 21, Leiningen and the Tolglow CI Afterglow pin `0258712873bd04bc8aeced2a44b0ad29095fee27`. From the matching Tolglow checkout, run either script with `AFTERGLOW_ROOT=/path/to/afterglow lein run -m clojure.main /path/to/script.clj`. The baseline script is `current-run-capture.clj` and the candidate script is `selected-run-capture.clj`.

The visualization shows beats relative to the starting model. The candidate's absolute pitch beats are 2.50, 2.75 and 3.00. The independent reviewer also reproduced missing end metadata, a post-end pitch leaking into the recording, and a wrong attachment on earlier candidate revisions. Those development revisions are preserved in #1047.
