# Buffered Live bridge with the shipped Studio Capture panel

The rehearsal combines draft [#817](https://github.com/tolgraven/tolglow/pull/817) with master after [#1168](https://github.com/tolgraven/tolglow/pull/1168). Source commit [914f23a2393017c23af86df9a28874acec88d407](https://github.com/tolgraven/tolglow/commit/914f23a2393017c23af86df9a28874acec88d407) has the independently tested tree in revisions.txt. The [replay scripts](https://github.com/tolgraven/tolglow/tree/cfff07cad7d64dc3ee09b5a57712c36e17da85ba) are identified by checksum.

Chromium exercised the release Studio bundle with a loopback simulated Live companion. The stale take was rejected, the current clip received its expected notes, and its downloaded MIDI matched the REPL. A separate test paused a send, saved a newer take, and verified the admitted send still wrote the original notes. Licensed Live, Max and physical Push remain open qualifications.
