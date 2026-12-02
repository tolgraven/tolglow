# Linked-knob acceleration

These captures exercise a linked knob in a running Tolglow show. The packet capture uses an in-memory sink and the production ArtDMX encoder. The screenshots use production Studio in Chromium 156.

## Reversing a moving dimmer

A knob turns up to full, down to 10% and then back to 20% within 170 ms. With a fast attack and a slow release, the recovered draft let the dimmer continue up to 65,533 out of 65,535. Keeping the brake already in use brings it to rest at 47,185 (72%) before it descends to the requested 20%. At a 10 ms sample interval the encoded dimmer reaches that final value 700 ms earlier.

![Captured 16-bit dimmer for three rapid turns](knob-reversal-artdmx.png)

The [capture archive](tolglow-914-artdmx-evidence.zip) contains all 948 datagrams, timing tables, source pins, and scripts to decode and compare the results. The [planning measurement](planning/README.md) counts how often the show calculates a motion plan when the knob turns and when a frame reads its value.

## Switching a mapping to whole numbers

The operator can set acceleration for a continuous link and then switch the draft to whole numbers. Studio keeps the value if the operator switches back. Saving a whole-number link sends attack and release to the show and leaves acceleration out. The corrected Studio and show owner both use 8c3370ec. The first image shows the original failure, and the second shows the saved mapping.

![Switching a continuous mapping to whole numbers and saving it](studio/steps-transition.gif)

[Original form](studio/steps-before.png) · [Saved mapping](studio/steps-after.png)

## Editing a saved mapping

Editing the From endpoint on the saved link keeps its REPL-authored To endpoint of 7/8 and acceleration of 3/4 beat exact on the wire and in the show. The replay also changes the curve and direction, edits a whole-number link and turns the knob to 1/3 from the REPL. The owner retains the fraction and Studio displays 0.333.

![Saved mapping after the live edits](studio/continuous-row-edits.png)

[Browser and REPL replay](studio/README.md) · [Final browser report](studio/fixed-report.json)
