# Push 3 held encoder across cue selection

This Linux replay ran the actual Tolglow Ring `/push-display` route, re-frame Room strip and 960 × 160 Chromium Room renderer. The fixture started Merlot Level at `0.60` and Ember Level at `0.40`, with each cue lighting four of the eight fixtures. Both cues remained running throughout.

| Replay | Tolglow | Afterglow | Completed transfer pairs |
| --- | --- | --- | ---: |
| Before | `6312005333f112ed383e44d450626644dbf906ab` | `b2acbb233d49b96a896822bfc029a57a8dba2fdf` | 121 |
| After | `b379a156fa2f623ccf6699653415359180f04725` | `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee` | 205 |

The scenario selected Merlot and held Select so pressing another active cue pad would select it without ending either cue. The virtual Push 3 sent `90 08 7f` to touch the bound encoder, `90 24 7f` to select Ember and `b0 4f 01` for one clockwise detent. The encoder’s active gesture stayed on Merlot in both revisions.

On the earlier pair, the touch feedback switched to Ember on selection, expanding Ember Level at `0.40` even as the held detent raised Merlot Level to `0.61`. On the corrected pair, touch feedback kept Merlot’s instance ID. Ember’s Level card stayed compact during the held detent. Releasing and touching again expanded Ember Level, and the next detent raised Ember to `0.41` while Merlot held `0.61`.

For each pair the verifier checked eight completed frames, the selected and touched instance IDs, both live parameter values, the corresponding lights’ emitted values, card height and labels, canvas geometry, scene identity and PNG digest. The in-memory backend opened and closed once per run. Both runs reported zero browser and transfer errors.

The isolated test used virtual MIDI and an in-memory USB backend. No lighting output adapter was armed. It ran on December 2, 2026 with JDK 21.0.13, Chromium 156.0.8078.79 on SwiftShader, Playwright Core 1.65.1 and a scoped Shadow CLJS 3.5.14 release. The compiled display assets were verified against their recorded digests. Both source trees and the shared Afterglow resources were checked against Git blob hashes for each pair.

The [comparison PNG](push3-held-encoder-before-after.png) shows the two held-detent frames at native scale. The [eight-state GIF](push3-held-encoder-replay.gif) uses editorial holds. The [before receipt](../old/receipt.json), [after receipt](../fixed/receipt.json), [replay script](../replay.clj) and [verifier](../verify.py) include the detailed evidence. Physical Push 3 qualification remains open.
