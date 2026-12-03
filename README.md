# GC pause overlap in a weighted-venue capture

![Two completed producer renders on the same elapsed clock, with a recorded GC pause highlighted on the second row](gc-overlap.png)

[4.4-second GIF](gc-overlap.gif) · [Saved timing receipts](weighted-receipts.edn) · [CLI output](outliers.txt) · [Plotted rows](witness.tsv)

One local Linux diagnostic used OpenJDK 21.0.13 with G1, 2,048 pixels, 64 moving
heads and in-memory ArtDMX. It warmed up for 160 slots, then delivered 240
complete packets in 240 measured publisher slots. The report joined all 91
completed producer renders. Five had a positive lower bound for overlap. JFR
recorded 18 top-level GC pauses across the full recording, including warmup and
drain. The calibration offset bracket was 2,186 ns.

The longest completed render in this capture, slot 227, had zero recorded GC
pause overlap. Slot 259 had a 13.098–13.104 ms overlap bound. Those intervals
describe clock overlap in this diagnostic capture. Per-render CPU and stage
costs remain unknown. [Tolglow #387](https://github.com/tolgraven/tolglow/issues/387)

## Provenance and replay

The capture source was Tolglow `087234094baaffe77b20bbd2beb9debbf4754598`
and Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`. The proposed branch
on master uses byte-identical versions of all six changed paths.
[Proposed report source](https://github.com/tolgraven/tolglow/blob/674d306ab8b9e02a739d5bef6e5d28ff68fd11d7/dev/tolglow/perf/weighted_live/report.clj)

The saved EDN retains relative capture timestamps, pause and calibration
receipts, publisher classifications, and packet-validation counts. Its 91
analyzed producer rows were checked for equality with those from the original
capture. Run the offline command from the proposed source checkout.

```sh
lein with-profile +benchmark run -m tolglow.perf.weighted-live.report \
  /path/to/weighted-receipts.edn 5
```

Increase the last argument to `91` to see every measured producer row, including
slot 259. To regenerate the still and GIF from `witness.tsv`, run
`python3 render-evidence.py` with Matplotlib and Pillow.

The matching opt-in capture used the same pin and this workload. The capture
producer used two JVM-visible processors and two effect workers.

```sh
JAVA_TOOL_OPTIONS="${JAVA_TOOL_OPTIONS:-} -XX:+UnlockExperimentalVMOptions -XX:-UseFastUnorderedTimeStamps -XX:ActiveProcessorCount=2" \
  lein with-profile +benchmark run -m tolglow.perf.weighted-live \
  target/live-weighted-pauses.edn 2048 160 240 --gc-pauses
```
