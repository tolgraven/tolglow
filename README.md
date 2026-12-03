# Guitar pitch and confidence in #912

The final pluck is A2 at 110 Hz in every failing played window. E2, an earlier
A2, and D3 are still ringing through the same analysis span. The unchanged
full-band cycle extractor finds a longer recurrence near 36.74 or 55.11 Hz
and withholds the shape at confidence below 0.8. The isolated final A2 measures
110.218 Hz with confidence between 0.9921 and 0.9949 in those same 16 guarded
windows.

The [offset sweep and capture-worker receipt](https://github.com/tolgraven/tolglow/tree/0b4310086ea552735c556ac740396d84911af069/offset-sweep-2026-12-03)
contains 117 played guitar windows. The guard passes 101 for confidence. Of
those 101, seven land within 1 Hz of the final A2 and 94 return a longer
recurrence. There are 16 confidence misses, all in the fourth played bar
(zero-based bar 6). The zero-offset control on master also misses this bar at
120 and 180 BPM.

## Input and analysis identity

The probe starts with the production fixture at 48 kHz, eight bars and seed
676. It renders separate note events in the fixture’s exact order using one
seeded `java.util.Random`, the same integer string lengths, the same feedback
and damping, and the same per-note clamp during accumulation. The complete
reconstructed mix must equal the production passage sample-for-sample as doubles
and byte-for-byte as signed 16-bit PCM before the probe runs the extractor.
The probe retains the PCM hashes in the receipt. Each examined failing job
also has a sum of per-stem peaks at most 0.505, below the clipping limit
throughout that job's input.

The probe uses the production `advance-bank` and `finish-job` with the original
480-sample blocks and replay horizon. It matches all 222 guitar window records
from the guarded replay and all 21 from the unguarded zero-offset replay,
including exact frequency and confidence. The full-band handoff arrays also
match their exact source PCM slices. The four isolated plucks and selected
sums are then run through the unchanged production `analyze-cycle` at each
of the 18 failing windows. The entire 3,200-sample YIN span is inside the
ring-down of all four plucks in all 18 cases. The earlier capture receipt
uses quantized PCM and has the same played-window statuses as replay. The
per-note attribution here uses the exact floating-point replay jobs.

## Which recurrence wins

The individual E2, first A2, D3 and final A2 plucks measure 82.545, 110.218,
147.014 and 110.218 Hz, respectively. Their separate aperiodicities are
0.0017–0.0079 in the guarded failures. The slight tuning offsets are consistent
with the fixture’s integer delay and its two-sample Karplus–Strong average.

At the final A2 period, the mixed normalized difference is 0.2681–0.3606.
Shifting the entire mixture by around 871 samples or 1,306 samples improves
alignment. The 871-sample shift aligns two A2 cycles, about one and a half
E2 cycles, and approximately eight cycles of the third D3 harmonic. The
two A2 cycles also align three cycles of E2's second harmonic. The
1,306-sample shift aligns three A2 cycles and about four D3 cycles. Residuals
from the other components keep the full-mix minima above 0.2, so YIN chooses
its deepest dip through the fallback and `1 − aperiodicity` stays below 0.8.
A small change to the window can swap which minimum wins. At 120 BPM and
zero offset, E2 with the two A2 plucks already selects the 871-sample dip
with aperiodicity 0.1299. The two A2 plucks with D3 have a strong
1,306-sample dip at 0.0051, and YIN picks the earlier A2 dip at 0.1401
because it crosses the 0.2 threshold first. With all four plucks, the A2
dip rises to 0.3573 and the 1,306-sample dip wins at 0.2204.

| Unchanged YIN input in the 16 guarded failures | Estimated Hz | Confidence |
| --- | ---: | ---: |
| All four plucks | 36.7397–36.7417 or 55.1005–55.1088 | 0.7796–0.7997 |
| Final A2 alone | 110.2181–110.2182 | 0.9921–0.9949 |
| Both A2 plucks | 110.2181–110.2182 | 0.9930–0.9953 |
| Both A2 plucks and D3 (remove E2) | 110.1370–110.2960 | 0.8550–0.8702 |
| E2 and both A2 plucks (remove D3) | 55.1068–55.1104 | 0.8512–0.8817 |
| E2, D3 and first A2 (remove final A2) | 82.6831–82.9619 | 0.5058–0.6857 |

All rows below end in the same nominal final A2. The exact sample ranges,
selected fractional lags, normalized differences near candidate pitches,
and isolated-note results for each row are in [verified.edn](verified.edn).

| Revision | BPM | Offset (ms) | Mixed Hz | Aperiodicity | Confidence |
| --- | ---: | ---: | ---: | ---: | ---: |
| Guard | 120 | −10 | 55.10882 | 0.21121 | 0.78879 |
| Guard | 120 | 0 | 36.74040 | 0.22041 | 0.77959 |
| Guard | 120 | +1 | 36.73972 | 0.21969 | 0.78031 |
| Guard | 120 | +2 | 36.73986 | 0.21100 | 0.78900 |
| Guard | 120 | +5 | 36.74103 | 0.20936 | 0.79064 |
| Guard | 120 | +8 | 36.74175 | 0.20917 | 0.79083 |
| Guard | 120 | +10 | 36.74144 | 0.21081 | 0.78919 |
| Guard | 180 | −30 | 36.74103 | 0.21078 | 0.78922 |
| Guard | 180 | −20 | 55.10054 | 0.20031 | 0.79969 |
| Guard | 180 | −5 | 55.10673 | 0.21390 | 0.78610 |
| Guard | 180 | 0 | 55.10704 | 0.20947 | 0.79053 |
| Guard | 180 | +1 | 36.74127 | 0.20838 | 0.79162 |
| Guard | 180 | +2 | 36.74108 | 0.20480 | 0.79520 |
| Guard | 180 | +5 | 55.10073 | 0.20855 | 0.79145 |
| Guard | 180 | +8 | 36.74067 | 0.21554 | 0.78446 |
| Guard | 180 | +10 | 36.74009 | 0.21004 | 0.78996 |
| Master | 120 | 0 | 36.74344 | 0.21583 | 0.78417 |
| Master | 180 | 0 | 36.74008 | 0.21088 | 0.78912 |

The original played-window requirement is still open. To qualify transport
timing against a single known pitch, use the existing sine/synth controls or the
exact isolated plucks while preserving this fixture as a polyphonic case. If
cycle mode must follow the latest note in a mixed input, give it an explicit
note or stem selector and test that contract on these same mixtures. An
isolated A2 works with today’s extractor. Lowering the confidence cutoff alone
would admit the longer recurrences measured above.

## Run on a JVM

The script reads immutable source from Tolglow `2950ad24ec00780a8f7cff36057b080910c923a8`
(guard) and `f23d41127e4ae3761e4128469f011c564eec6624` (master), and
`afterglow.time` from Afterglow `8c4cb0646dbf185c70d39b3b1cd267f87eb602e9`.
It also reads the published offset sweep at
`0b4310086ea552735c556ac740396d84911af069`. Set `TOLGLOW_ROOT` and
`AFTERGLOW_ROOT` to checkouts containing those commits. Set
`CLOJURE_CLASSPATH` to Clojure 1.12.7 and its spec dependencies. With the
Clojure CLI, that classpath is available from the command below.

```sh
export CLOJURE_CLASSPATH="$(clojure -Sdeps '{:deps {org.clojure/clojure {:mvn/version "1.12.7"}}}' -Spath)"
./run.sh > reproduced.edn
cmp verified.edn reproduced.edn
```

The recorded run used Linux OpenJDK 21.0.13. The receipt stores the PCM hashes.
