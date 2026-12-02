# Fixture-origin membership in the weighted venue

The weighted show advances physical membership before it samples the paint and beam weights. The four moving spheres call `afterglow.spatial.geometry/fixtures-in` on the show owner. That path tests fixture origins in the X-index window and reports membership to the physics transition code. Optical sampling still uses the committed emission and the weighted field separately.

The control revisions are Tolglow `6a3e999754ec9b90b051b071994ae33a783d6812` and Afterglow `a1f0a2951eb94ca6419162c439d09838dc0d5811`. The experiment only installs its alternate query inside the benchmark JVM. It keeps the production X-index window, inverse transform and nested `Math.hypot` arithmetic. The variant combines the prepared sphere's Boolean predicate with primitive arithmetic. The benchmark executes the current query for other shapes and the original predicate for non-double positions on untransformed spheres. [Weighted venue](../weighted-venue.md) · [Issue #387](https://github.com/tolgraven/tolglow/issues/387)

## Shared Linux results

The 20,000 RGBW pixels, 64 moving heads, eight washes, mixed chart and four moving spheres ran under OpenJDK 21.0.13 with one reported processor, a 768 MiB heap and one spatial worker. The application still configured two effect workers. Load varied while the experiment ran. Treat the absolute times as diagnostic.

The paced control used the normal scheduler at 40 Hz and inspected encoded ArtDMX in memory. After 160 warmup slots it sent all 240 measured slots with 26 fresh and 214 held sources. It completed 40 render attempts, with median and p95 times of 128.27 ms and 183.62 ms. Its profile counts below include warmup and measured scheduler renders. The sample stacks overlap, and counts for allocation samples are unweighted. The scheduled-render scope excludes initialization and separate output and effect-worker stacks.

| Stack included | CPU samples | Allocation samples |
| --- | ---: | ---: |
| Scheduled render | 506 | 946 |
| Tolglow spatial advance | 328 | 612 |
| Afterglow physical observation | 60 | 77 |
| Fixture-origin membership query | 39 | 21 |
| Physical origin transition construction | 16 | 54 |
| Weighted field sampling | 234 | 388 |
| Clear-air radial beam query | 96 | 111 |

A separate metered live control observed 76 sphere queries in the six-second window. The queries consumed 307.11 ms of owner CPU during 7,450 ms of process CPU and allocated 11,901,792 bytes. This run delivered 216 slots and completed 18 renders under heavier load. The metered lane measures the four-query contribution to a running show. Use the uninstrumented arms for cadence comparisons.

The fixed-step comparison alternated A/B and B/A on successive ticks. It matched the full model, ordered intents, selected compact preview fields within the existing host oracle's tolerance, and all 11,060 ArtDMX packets byte for byte across 70 paired frames. Each tick ran four sphere membership queries. The nine additional geometry cases compare the two queries across boundaries, mixed numeric coordinates, transformed spheres, a ball and a compound shape.

| Fixed-step metric | Baseline p50 / p95 | Candidate p50 / p95 |
| --- | ---: | ---: |
| Four origin queries, owner thread CPU | 12.18 / 17.58 ms | 10.33 / 13.51 ms |
| Four origin queries, elapsed | 12.17 / 35.95 ms | 10.44 / 15.48 ms |
| Four origin queries, allocated bytes | 662,656 / 677,488 | 670,208 / 685,040 |
| Complete owner tick, elapsed | 148.34 / 258.59 ms | 153.06 / 236.98 ms |

The 1.85 ms lower median query CPU corresponds to a 15.2% reduction at that stage. The complete-tick median increased. The fixed-step lane uses a direct in-memory sink and omits scheduler cadence, network, subscribers, Studio and hardware. The [`fixed-large.edn`](fixed-large.edn) receipt logs each measured tick. The scheduler control also omits network, Studio, subscribers and hardware.

To reproduce the scheduler-stack counts, start a fresh JVM with a flight recording and process the completed recording. Use the same heap and one reported processor for a shared Linux diagnostic. The aggregation excludes stacks outside the scheduler's render entry point. [Recorded counts](jfr-tally.edn)

```sh
export AFTERGLOW_ROOT=../afterglow
probe_classpath=$(lein with-profile +benchmark classpath)
java -XX:ActiveProcessorCount=1 -Djava.awt.headless=true -Xms768m -Xmx768m \
  -XX:-UseZGC -XX:StartFlightRecording=filename=weighted.jfr,settings=profile,dumponexit=true \
  -cp "$probe_classpath" clojure.main -m tolglow.perf.weighted-live weighted.edn 20000 160 240
java -cp "$probe_classpath" clojure.main \
  -m tolglow.perf.weighted-membership-jfr weighted.jfr
```

## Physical-host comparison

Use clean adjacent detached checkouts of this experiment commit and Afterglow `a1f0a2951eb94ca6419162c439d09838dc0d5811`. From the Tolglow checkout, run the parity lane first. The process exits nonzero on a geometry, state, preview or packet discrepancy.

```sh
export AFTERGLOW_ROOT=../afterglow
capture_root=$(mktemp -d "${TMPDIR:-/tmp}/weighted-membership.XXXXXXXX")
tolgraven-cpu run --mode host -- lein with-profile +benchmark run \
  -m tolglow.perf.weighted-membership fixed "$capture_root/fixed.edn" 20000 30 40
```

Then run separate JVMs in A/B/B/A order with the same host wrapper, power mode, heap and processor settings as the capture baseline. Keep other test and graphics work out of the measurement window. The `live-baseline` and `live-candidate` modes use the same uninstrumented scheduler and capture sink. The optional `live` mode times the original membership calls and is a separate diagnostic.

```sh
for lane in A1 B1 B2 A2; do
  case "$lane" in
    A*) mode=live-baseline ;;
    B*) mode=live-candidate ;;
  esac
  tolgraven-cpu run --mode host -- lein with-profile +benchmark run \
    -m tolglow.perf.weighted-membership "$mode" "$capture_root/$lane.edn" 20000 160 240
done
```

A whole-show improvement would show more fresh sends and lower median and p95 render time in both comparisons while preserving complete 240-slot delivery, zero incomplete packets and zero faults. Record all arms, even when the renderer exceeds 25 ms. The fixed-step packet digest gives a replay check at the same revision. The paced arms can render different slot histories as work completes.
