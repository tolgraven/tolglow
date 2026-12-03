# Push staging after a stage retires

The baseline is Tolglow `b38656bd13cbd0aa459de6b3639fdcd0274a0fbd`. The candidate is `4ce252510d9f119d518fbff385c21c26248ac6bf`. Both use CI-pinned Afterglow `baf6c3687ebb41400236971a99435c530fb2a937`.

Five regression tests ran on baseline code with the candidate’s test fixture. They produced 24 expected failures. The candidate passed 47 tests and 1,023 assertions across the Push staging, cue grid, vector encoders, capture, and descriptor namespaces.

The capture uses actual translated MIDI, the show owner and the Push display renderer. On both devices, hold Ember and its encoder, cancel Ember from the REPL, then press Pearl with Shift still held. The baseline receives no new stage. With the fix, Pearl stages on that press. The old pad and encoder input sends no command. A new encoder touch changes Pearl to 0.375 and releasing Pearl launches it once.

The comparison GIF uses the Push 2 display frames. The JSON files preserve both Push models’ MIDI input, owner receipts and cue instances. The software replay does not require a physical controller.

[Display capture](push-stage-release-recovery.gif) · [Baseline commands](base-wire.json) · [Candidate commands](fixed-wire.json) · [Regression logs](fixed.log)
