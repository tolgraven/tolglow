# Later Naut controller rehearsals

| Rehearsal | Recorded local commit | Recovered source | Confidence |
| --- | --- | --- | --- |
| Push XYZ and Studio Undo | `1b717e5a67d906ff2ee6a0c34632e02abc4865dc` | `recover/naut-693-xyz-probable` at `36afaa4520601380f1f3687a18ca7543c6c2204a`, tree `6d28535d5a86796ae80fb25d4ba409cab6ed7ec6` | Probable reconstruction from the inputs and the documented conflict resolution. The original commit and tree are unavailable for comparison. |
| Mirrored cue performer hold | `406e92dececedd090792286571cc7d0603456864` | `recover/naut-693-linked-desk-archive` at `35b18b03b2af987a894a739b582a66e53266a072`, tree `f567afbf9f770cdaf986095c7dd749e1e46cd707` | Exact match to the checksum-verified archive patch. The original commit’s tree and parent metadata remain unconfirmed. |

Both receipts specify Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`. [Push XYZ receipt](https://github.com/tolgraven/tolglow/pull/693#issuecomment-7366545957) · [Linked-desk receipt](https://github.com/tolgraven/tolglow/pull/693#issuecomment-7367874999)

## Source cross-check

The XYZ reconstruction merges #693 at `00e9b55c6e3c` into master `a0964981670e`. It keeps master’s two-line display acknowledgment comment in the sole `show.clj` conflict, then applies #997 through `a4ae74024fbc` and the original #1007 change `3ea41910d458`. Ordered cherry-picks produce the same tree as the follow-up merges. The #1007 query-window follow-up `fe919677cc34` is dated 03:42:56 UTC, after the 03:25:11 XYZ receipt. Applying [the portable XYZ source patch](xyz-probable-qualification.patch) to `a0964981670e` in a clean Git index reproduces the probable tree.

The linked-desk archive passed all 11 manifest checksums. Applying its `qualification.patch` to master `8cf5a5640a52` yields `f567afbf`. Independently, merging the probable XYZ reconstruction onto that master produces only the documented pure test registry conflict. Keeping the agent observation namespace and both Naut qualification namespaces, then applying `fe919677cc34`, yields the same `f567afbf` tree. This corroborates the XYZ recipe. [Private source handoff and manifest](https://github.com/tolgraven/tolglow-ci/tree/49073859d5e2c8137f900b034c65332dfe78c491) · [Cloud recovery receipt](https://github.com/tolgraven/tolglow-ci/issues/1#issuecomment-7400029016)

Each reconstruction changes the same 11 qualification paths relative to its master base. Five are byte-identical between the reconstructed trees, including the layout inventory, Push display launcher and replay, display replay test, and variation-control test. Three of the six differing qualification paths carry the later #1007 query-window change. The other three are the pure test registry, documentation index, and `show.clj`. The full trees differ across 64 paths. Master accounts for 61 of those paths, and the #1007 follow-up accounts for the other three.

## Historical verification

- The XYZ receipt records eight focused suites with 97 tests and 1,411 assertions, plus warning-free Studio and compute builds. Scripted MIDI drove the real Push 3 USB display for 91 header and payload pairs. Encoder lift committed the XYZ change as one history node. Studio Undo restored XYZ and preserved the separate Level edit. [Push XYZ receipt](https://github.com/tolgraven/tolglow/pull/693#issuecomment-7366545957)
- The linked-desk archive records eight focused suites with 99 tests and 1,420 assertions, a pure pass with 2,510 tests and 224,895 assertions, and warning-free Studio and compute builds. Scripted main and Extender MIDI and in-memory ArtDMX exercised the performer hold, motor echo, grace, and queued-write release. [Linked-desk receipt](https://github.com/tolgraven/tolglow/pull/693#issuecomment-7367874999)

This source cross-check used Git merges, patch application, and the archive manifest. Physical gestures and device appearance remain separate from the recorded scripted checks.
