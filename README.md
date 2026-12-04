# Combined Studio capture and Live bridge rehearsal

Tolglow master 09d32253 and the preserved combined #817/#1168 implementation 661603fc merged to tree 486cb67f. The paired Afterglow source is in revisions.txt. The test served the optimized Studio assets and connected to a deterministic Live companion fixture. The scripts are in the [original recipe](https://github.com/tolgraven/tolglow/tree/cfff07cad7d64dc3ee09b5a57712c36e17da85ba).

The stale capture's Send and MIDI download returned 409 before any clip was created. Sending the current take created one clip with the blue cue. Reopening it only focused the clip. Its 70-byte MIDI download matched the REPL export. At a 390 px viewport the panel fit and Chromium reported zero page errors. A separate race suspended an admitted send, recorded a new take and verified the sent notes and eight-beat length still belonged to the first take.

JVM tests passed 147 tests with 1,648 assertions. Studio passed 800 tests with 6,327 assertions. Node passed 86 tests. Production Studio and compute builds emitted zero warnings. The hardware and licensed Ableton Live gates remain open for the two draft pull requests.
