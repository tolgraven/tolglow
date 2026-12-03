# Verify the recorded grid loop seam

Candidate Tolglow `b95b69a3cd408cf62e722a0f0d7a78ea4b101409` used CI-pinned Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`. The base replay comparison used Tolglow `1e37b88ebd8b133999e8fafc0b5483ef66c4d7d8`.

The sparse capture at beats 0, 3.875 and 3.98 selects a 1/8 loop grid with a −0.02-beat offset. Its 768-frame rehearsal produced zero early lit packets, lit at the pickup, and kept its level across the next downbeat. A second fixture started at level 0.1 in both groove modes, and straight playback moved the attack to beat 4.0. All 1,192 manually tempo-changed frames matched their expected state. Two stops held a single hash for 30 and 24 frames respectively. Both genuine version-one fixture replays matched the base packets and receipts.

Use the same classpath and base source option as the original review. [Probe](review.clj) · [Receipt](receipt.edn)
