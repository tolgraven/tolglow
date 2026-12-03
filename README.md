# Bass-pitch release rehearsal

Tolglow `dcd27378df19bedcf9b5749715a5fcaad6ef122d` and candidate `3ed3dc18ef5dc39ed53ee687525e4a26d2a5f9d8` used the CI Afterglow pin `0258712873bd04bc8aeced2a44b0ad29095fee27`, OpenJDK 21.0.13 and Leiningen. The candidate is based on master `82b756d75bf156c92df45dc0b47bc66730d4742d`. The changes between those two master revisions leave recording, rehearsal playback, the focused test file and the CI pin unchanged.

The regression feeds synthetic audio feature blocks through the production capture callbacks of a one-bar rehearsal. A pitch route drives the chorus wash. The real show owner records its committed routing ports, then another take replays the bundle through the same callbacks without the feature injector. The in-memory sink supplies all 16 output digests.

| Resolving beat | Input | Recorded level | Master replay level | Candidate replay level |
| --- | --- | ---: | ---: | ---: |
| 0.50 | 60 Hz | 25% | 25% | 25% |
| 0.75 | Pitch lost | 0% | 25% | 0% |
| 1.00 | 72 Hz | 32.5% | 32.5% | 32.5% |

Master delivered all rows, but kept the wash at 25% for the pitch-loss frame. The recorded digest was `-90885790` and master replay produced `731902714`. The candidate matched every digest. Its expanded test adds a second closure at the last pitch row, a recording that begins with an already-open gate, a parallel stem track, a Transit round trip, an out-of-range closure and a one-row bound. The logs supply the red and green test output. The visualization charts the measured wash parameter rather than live fixture brightness.

From the candidate checkout with the pinned Afterglow repository available, run `AFTERGLOW_ROOT=/path/to/afterglow lein test :only tolglow.signal-tracks-test/a-rehearsal-recording-replays-pitch-loss-and-reopening`. The original red run applied the first three-phase regression to master. The current expanded regression also tests a fourth phase and the previously open starting gate.
