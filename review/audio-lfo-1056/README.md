# Tolglow #1056 packet replay

The replay uses Tolglow master `53380b550a044f70187c98bc6c1502f643601fad`, the fix `e73decbeb269b10dde4d1e6b89b6c6d749f5f25f` and paired Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`. Local runs used OpenJDK 21.0.13 and Leiningen 2.13.1.

Fetch the draft branch `codex/audio-lfo-extractor-generation-1056` into a Tolglow checkout and fetch the pinned Afterglow revision. Run these commands from the evidence directory with both checkout paths supplied.

```bash
./replay.sh /path/to/tolglow /path/to/afterglow baseline
./replay.sh /path/to/tolglow /path/to/afterglow corrected
```

The script uses separate scratch checkouts. The baseline uses unchanged production sources and copies only the packet regression and receipt test into its test tree. It exits 1 on the five expected stale-result assertions. The corrected run also exercises Studio's actual Transit command and committed state handler. All output is captured in memory. The receipt delivers deterministic completed-window results through the current capture callbacks, compares the emitted first dimmer byte and uses a separate focused run to exercise the real worker and injected PCM.

| Code and input | Held at beat 9 | After resume | Accepted sequence after sending the fresh window |
| --- | ---: | ---: | ---: |
| Master, control | 159 | 191 | 1 |
| Master, delayed old window | 159 | 120 | 2, the stale window |
| Corrected, control | 159 | 191 | 1 |
| Corrected, delayed old window | 159 | 191 | 1 |

`baseline.log` and `corrected.log` include the raw packet receipts. `focused-tests.log` records the test run covering owner behavior, capture, shape bank and worker, Studio paced input and full-save persistence. `render_receipt.py` draws the PNG and GIF directly from the logged packet values.
