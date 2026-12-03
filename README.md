# Partial PCM across a possible-overflow warning

The source reproduces the short post-warning case from the recovery test in PR #1060. It injects two 240-frame reads at 48 kHz. The first is a constant PCM signal and the second is silent, with a possible-overflow warning at the second read. The capture-only JVM manager runs to EOF. No audio device opens.

The probe records the decoded PCM block at the real worker’s analysis handoff. The original code handles the block after the probe copies those samples. The worker’s public waveform and counters are in the EDN receipts. The plots use the copied frames directly. In the fixed panel, the blank 0–5 ms interval has no published samples. The flat trace from 5 to 10 ms is the silence read by the fixture. The GIF reveals the three records in order for readability.

| Revision | Frames published | Prefix discarded | Confirmed device loss |
| --- | ---: | ---: | ---: |
| Master before the fix `53380b55` | 480 | 0 | 0 |
| Merged fix `d2899766` | 240 | 240 | 0 |

Run `bash reproduce.sh /path/to/tolglow /path/to/afterglow` with Clojure, Leiningen, Matplotlib and Pillow available. The runner uses exact Git objects for both Tolglow revisions and Afterglow `7cb560a9`. Set `EVIDENCE_LEIN_OFFLINE=1` to reuse a populated Leiningen cache.
