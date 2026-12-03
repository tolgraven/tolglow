# Studio replay and combined look check

The replay alternates the two Chromium captures from evidence commit `fdc50c65f4381746614a93202c8ce4ff53300cc2`. It adds a label above each full screenshot and holds each state for 2.2 seconds for reading. Frame 6 shows the group rows. Frame 7 shows the stage meters. The moving-head aim and 140 strip-pixel count on the labels come from `browser-look.json`.

The Chromium capture used Tolglow measured-look head `858e81230f4276030e7d8f8abd095f6c1a7518c2`, paired Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6` and the unchanged optimized Studio frontend from Tolglow `32bf838d1a07`. The original screenshots are inherited unchanged. [Original browser provenance and checks](README.md)

## Independent combined verification

On master `9cf2e5ceac241442543d71c50141810ccd8a344d`, dry-merging measured look `858e81230f4276030e7d8f8abd095f6c1a7518c2` and owner forecast `f6aea8b253be8fcd00cfed843b3897f51cfe5efa` in both orders produced tree `80e464759d7bc1e475d6e22c4edfb27240fc0355`. The reviewer used `git merge-tree --write-tree` with a temporary two-parent commit for each first step, then archived `src`, `test`, `resources`, `dev` and `docs` from the result. OpenJDK 21.0.13 and the pinned Afterglow source ran the combined harness and the measured-look, prediction and agent-observation tests.

The combined 67 tests and 1,669 assertions passed. In the added case, the full version-2 look projected from the candidate's hypothetical packet matched `(show/look runtime)` after the independent launch on a virtual clock at one bar. The inspection left the owner state identical and emitted zero extra packets. This case used two synthetic RGB fixtures and an in-memory sink. The test invokes the internal `observation/look-section` comparator to derive the forecast look.

[Combined verifier](combined-verify.clj) · [Observed JVM output](combined-jvm.log)
