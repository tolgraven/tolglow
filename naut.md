# Naut fixture resolver comparison

Use Tolglow `53cedcb97cd3788ac2a018206875a45f604e67ac` throughout. Baseline Afterglow is `b191f62a1a4f48bf97af9c85d461fa2254aa32e6` and candidate Afterglow is `6f75a8d8ed2d38d299613b3ba377e7fc41e0aa85`. Use the same approved Naut wrapper, Java build and ordinary tiered compilation in both checkouts. Record the effective JVM flags, processors, worker count and host load. Wait for the separate quiet benchmark window after the existing Naut queue.

Check fixed-clock correctness on both revisions first. Let `archive` point to this evidence directory, `output` to an existing private output directory, and `ag` to a pinned Afterglow checkout. From the Tolglow checkout, set `arm` to `A` or `B` and run this command in a fresh JVM under the approved wrapper.

```sh
export AFTERGLOW_ROOT="$ag"
cp=$(lein with-profile +benchmark classpath)
java -Djava.awt.headless=true -cp "$cp" clojure.main \
  "$archive/replay.clj" "$output/parity-$arm.edn" 2048 112 160
```

Use the same classpath to verify the two receipts.

```sh
java -Xmx128m -cp "$cp" clojure.main "$archive/compare.clj" \
  "$output/parity-A.edn" "$output/parity-B.edn"
```

The Linux reference printed the same raw `:parity` EDN vector in all four arms. Its SHA-256 is `62685e0e8550288704abee5de3f6182637905c6483bde51febb22a0662494bc0`. On Naut, require equality between the two receipts and between each host and its isolated renderer. Keep Naut’s measured digest with its own receipts because math intrinsics can differ across architectures. The four Linux arms each covered 16 frames, 288 ArtDMX packets, 4,359,168 compact value and mask bytes, 461 ordered events and one placement edit.

Then run four fresh scheduled capture JVMs in A1, B1, B2, A2 order. Set `ag` to the appropriate checkout and `arm` to the new arm name each time. Keep the approved wrapper fixed.

```sh
AFTERGLOW_ROOT="$ag" lein with-profile +benchmark run \
  -m tolglow.perf.weighted-live "$output/weighted-resolve-$arm.edn" 2048 160 240 \
  --producer-stages
```

Keep the raw EDNs for all four arms. From `:frame-stage-receipts`, report p50/p95/p99 elapsed and producer CPU separately for `:producer` and `:resolve-frame`. Report fresh completions, renders within 25 ms, ready-by-deadline and the publisher’s current, held, older and idle counts. Keep missing publisher rows explicit. Each sink receipt on this rig should cover 18 ArtDMX universes. Preserve heap, GC and window allocation data with the counters. This scheduled comparison includes the same stage instrumentation in all four arms.
