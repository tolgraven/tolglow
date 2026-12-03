# Independent recorded grid review

- Candidate Tolglow `26dd70d6de66330764af5222a6d7cc7e38fa8d7b`
- Comparison Tolglow `1e37b88ebd8b133999e8fafc0b5483ef66c4d7d8`
- CI-pinned Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`

The capture-only probe records kick RMS through the actual audio callback and a bounded signal recorder. It runs the product rehearsal with a tempo change from 124 to 180 and then 70 BPM, two stops, and two loop iterations. The seam test separately records one attack at beat 3.98 inside `[0,4)`. It records the default grid refusal from both `prepare` and the real rehearsal.

The raw compatibility comparison replays the genuine version-one ordered and beat fixtures. It runs the capture on the candidate and then reloads the pre-change rehearsal source in the same classpath for comparison. Both old fixtures delivered two rows and had identical receipts, gesture results and DMX hashes.

Run `review.clj` on the candidate's Leiningen classpath with `test` on the classpath and the paired Afterglow sources available. Set `TOLGLOW_1067_BASE_REHEARSAL` to the comparison revision's `src/tolglow/rehearsal.clj`. `receipt.edn` contains the exact observations.
