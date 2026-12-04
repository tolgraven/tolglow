# Agent turns on a linked dimmer

A synthetic 4/4 show runs at 120 BPM. A REPL command links a knob to a live dimmer with a one-beat attack and release. Agent A turns it toward 100% at beat 0.25, Agent B turns it toward 10% at beat 1.05, and Agent A requests 90% at beat 1.25. At beat 4, Agent A requests 55%. Both captures run those commands through the public agent tool and capture the actual encoder output in memory.

The chart plots universe 1, channel 1. Dots mark the captured bytes at logical owner ticks. Steps hold the most recent byte between ticks. GIF pacing is for viewing. The fixture uses no lighting hardware or network output.

## Captured result

- Baseline. The third turn was accepted. The encoded channel changed from 153 to 178, 204, and 229.
- Candidate. The third turn returned `rejected / rate-limited` for bar 0, limit 2, on `level` of instance `0:1`. The admitted envelope kept moving from 153 to 127, 102, 76, 51, and 26.
- Next bar. Both captures accepted the turn at beat 4 and reached 140. The candidate moved through 26, 51, 76, 102, and 127 on the way.

The two arms produced 56 packets each. All 13 packets before the third turn match byte for byte. The repeat on final Tolglow revision `b630fe2099` also matches all 56 candidate packets, commands, logical times, and receipts captured on `e258517b45`.

## Reproduce

Use Java 21, Leiningen, Python with Matplotlib and Pillow, and both Git checkouts with the revisions below. Run the commands from this directory. The launcher archives exact source, resolves dependencies with Leiningen, and uses `TMPDIR` for the archived trees when set. Optionally provide `TOLGLOW_JVM_CLASSPATH` pointing to a file containing the matching `lein classpath` output.

```sh
bash capture.sh /path/to/tolglow /path/to/afterglow baseline.json
TOLGLOW_REVISION=b630fe20995fcadb8fa49918cb48244c566def28 bash capture.sh /path/to/tolglow /path/to/afterglow candidate.json
python3 verify.py baseline.json candidate.json comparison.json
python3 render.py baseline.json candidate.json .
```

Tolglow defaults to the baseline `9bbd80749bde3b0dec2f04cbfd94f1df380ecbc3`. The paired Afterglow revision for both arms is `dde534b4618eab0747e04ef53177df9b087c9127`.

The raw captures contain proposed commands, observed receipts, logical owner times, and full ArtDMX datagrams as base64. Verification decodes the datagrams, checks framing and the plotted byte, and checks equality of proposals, times, and all packets before the third turn. See `comparison.json` for exact source revisions, capture hashes, refusals, and channel byte samples.
