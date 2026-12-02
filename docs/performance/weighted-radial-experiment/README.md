# Radial miss rejection in the weighted venue

The 20,000-pixel, 64-head weighted venue runs four moving optical volumes. Afterglow #121 chooses a certified radial reader once per compatible volume and avoids repeated dispatch and range checks. All 32 volume queries in eight instrumented show ticks used that reader. It still visited all 20,064 emitters per volume, for 642,048 radial kernel calls. The prior scheduled-render profile recorded 96 radial stacks in 506 CPU samples. [Prepared reader](https://github.com/tolgraven/afterglow/pull/121) · [Profile](../weighted-membership-experiment/README.md)

The candidate uses a conservative lower bound to skip the two nearest-point distance calculations for rays too far behind the lens or too far from both meridian candidates. It retains the original distance calculation and optical contact for the remaining rays. The probe leaves margin around the cutoff for `Math.hypot` rounding. The separate counting build classified 100,813 calls behind the lens and 212,209 meridian misses, 48.75% of visits combined.

## Capture-only correctness

The fixture patch, four moving volume controls, two effect workers and single spatial worker are shared across both arms. Sixteen deterministic frame pairs matched the complete model, ordered intents, compact preview projection within the existing oracle tolerance, and all 2,528 in-memory ArtDMX packets byte for byte. The packet SHA-256 was `1458ad4da4d7ddbeac6132582ed7e5ba11bff4f8cd7c77d97c7df0e01d0d0fe7`. The differential also covered 51,512 radial cases, including boundaries, finite range, occlusion and very small and large inputs. The fixed replay raised the effect worker timeout from 500 ms to 10 s after a cloud timeout. The paced arms kept the standard timeout.

## Shared Linux scheduler comparison

The live 40 Hz scheduler ran in four separate OpenJDK 21.0.13 JVMs in A/B/B/A order. Each JVM reported one processor and used the benchmark profile's 768 MiB heap. The source pins were Tolglow master `6a3e999754ec9b90b051b071994ae33a783d6812` plus the benchmark-only commit `d5caf04c173500745ea152d41531255dccddaa06`, and Afterglow `a1f0a2951eb94ca6419162c439d09838dc0d5811`. Only the B arms loaded the source from `radial-miss.patch` ahead of the unchanged Afterglow checkout on the classpath. Each arm had 160 warmup slots and 240 measured slots. Shared load varied between 5.78 and 8.80 at the run boundaries. Correctness jobs also overlapped portions of the comparison. Idle deliveries and scheduler misses made this a diagnostic trial.

| Arm | Sent / 240 | Fresh | Held | Idle | Late | Completed renders | Render p50 / p95 |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| A1 baseline | 159 | 3 | 90 | 61 | 5 | 8 | 613.53 / 1177.47 ms |
| B1 candidate | 171 | 2 | 49 | 116 | 4 | 5 | 908.75 / 1595.60 ms |
| B2 candidate | 128 | 2 | 41 | 78 | 7 | 5 | 827.21 / 2005.39 ms |
| A2 baseline | 181 | 7 | 120 | 52 | 2 | 13 | 374.91 / 1120.74 ms |

Each captured run had zero incomplete packets and zero instance faults. The candidate's fresh-source count and render time were worse in both comparisons. The trial establishes the emitter fanout and branch coverage. Whole-show benefit and a physical comparison remain unverified. The in-memory sink excludes network, hardware, subscribers and Studio. [Cloud receipt](cloud-summary.edn) · [Study issue](https://github.com/tolgraven/tolglow/issues/387)

## Reproduce with detached checkouts

Use this Tolglow commit with three adjacent detached Afterglow checkouts at `a1f0a2951eb94ca6419162c439d09838dc0d5811`. Name them `afterglow`, `afterglow-radial` and `afterglow-meter`. Run from Tolglow. The meter and fixed replay use one spatial worker. The meter uses a separate patch with counters.

```sh
experiment="$PWD/docs/performance/weighted-radial-experiment"
git -C ../afterglow-radial apply "$experiment/radial-miss.patch"
git -C ../afterglow-meter apply "$experiment/radial-meter.patch"

AFTERGLOW_ROOT=../afterglow tolgraven-cpu run --mode host -- \
  lein with-profile +benchmark run -m tolglow.perf.weighted-radial-experiment \
  ../afterglow-radial/src/afterglow/spatial/beam.clj 20000 16
AFTERGLOW_ROOT=../afterglow-meter tolgraven-cpu run --mode host -- \
  lein with-profile +benchmark run -m tolglow.perf.weighted-radial-meter 20000
```

Run the live comparison independently of the meter, builds and other workload. Retain the host wrapper settings, processor count, power mode and raw receipts. For a matched result, require the fixed packet check and all 240 sent slots, zero incomplete packets and zero faults. Compare fresh and held counts and render p50/p95 in each pair.

```sh
capture_root=$(mktemp -d "${TMPDIR:-/tmp}/weighted-radial.XXXXXXXX")
for lane in A1 B1 B2 A2; do
  case "$lane" in
    A*) afterglow_root=../afterglow ;;
    B*) afterglow_root=../afterglow-radial ;;
  esac
  AFTERGLOW_ROOT="$afterglow_root" tolgraven-cpu run --mode host -- \
    lein with-profile +benchmark run -m tolglow.perf.weighted-live \
    "$capture_root/$lane.edn" 20000 160 240
done
```
