# Verify stage ownership after remote cancellation

Tolglow `16cd16c1e6102247a013887d261d177f419c573f` used the unchanged CI pin `7cb560a92686aab8e034f15b3aa77c69efe76ddf` for Afterglow. The focused run executed all six original namespaces plus the included independent review probe. It passed 59 tests and 1,306 assertions.

The controller’s next Undo reaches live history after a remote operator cancels a stage, even before a feedback cycle. A stage-held button still owns its duplicate press and release. A stage whose open receipt is pending still intercepts Undo. Both Push 2 and Push 3 exercise all three cases through translated MIDI and show-owner commands. [Original review](https://github.com/tolgraven/tolglow/pull/1066#pullrequestreview-6168229328) · [Test receipt](test-receipt.txt)

The separate default workflow replay still produced the same captured packet sequence on both devices. [MIDI and DMX receipt](receipt.json) · [Push display still](push-2-redo-fork.png)
