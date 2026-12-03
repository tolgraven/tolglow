# Virtual Push staged-cue capture

The display frames and command traces were captured on the proposed #1042 source at `f6b8bf2fcd58abac388ba6848dbd0f7cf7be5666` over Tolglow master `f5302c65795188c37baa59774fed0ac479b42783`. The real Afterglow profiles, MIDI codecs and device session use the CI pin `0258712873bd04bc8aeced2a44b0ad29095fee27`.

The replay sends Shift and pad MIDI, lifts Shift, touches one encoder, turns it twice, lifts the encoder, then lifts the pad. Stage level advances from 0.25 to 0.5. The captured owner commands and receipts show one stage opening, two samples within one Push-owned history gesture, and one launch at level 0.5.

Push 2 uses the native Wayang-compatible AWT renderer with an owned image. Push 3 uses the shared Afterglow AWT renderer on its captured semantic display view. The cue rig is empty, the devices have captured MIDI transports, and no display or lighting hardware opens. The Push 3 layout is synthetic.

Run `java -cp "<test-classpath>" clojure.main capture.clj` against the stated source revisions and paired dependencies, using the test and development source paths. An optional output path follows the script name.

The separate grid-cancel replay stages and edits the cue, releases it to the next bar, and sends Delete while it waits. Its command traces record a pending launch at beat 4.0, an accepted cancellation, and zero instances after crossing the boundary. Run `grid-cancel.clj` in the same way as the display replay.

The held-launch test records the final owner ordering at `49dff5d95f0728311d6c279d7013fcf4741f8ccf`. It qualifies Delete after an immediate release has been held by an unrelated publication.
