# Sixty-four agent launches and one operator cue on the same beat

This is a functional reference for [Tolglow #830](https://github.com/tolgraven/tolglow/issues/830). Both source pairs use the same Afterglow revision, 2,048 pixels and 64 moving heads. The in-memory ArtDMX capture records one frame before the due beat, the due frame and one frame after it. A second show runs only the operator cue. Each frame contains 18 packets, sorted by universe before hashing. All six hashes match across the two Tolglow revisions.

The agent posts 64 one-shot cues through the public scheduling tool in one batch. The operator then schedules a different cue on its own RGBW pixel for beat 4.0. All 64 heads brighten and the operator pixel reaches [87 10 39 58], matching its separate control. The most recent 64 outcomes include 63 agent events and the operator event. The test independently verifies the evicted event in committed instances and output. A batch with 65 agent events returns invalid-schedule and leaves the queue empty. The forecast in PR #1226 reports 64 supported launches, zero unestimated and no cost until a measurement is supplied.

To repeat, use the benchmark classpath from [the measured fixture](https://github.com/tolgraven/tolglow/tree/e567ca721c61/dev/tolglow/bench_scheduled_launch) with the selected product's src and src/shared first. Use the three Git revisions listed in each EDN receipt to populate the properties below.

```bash
java -XX:ActiveProcessorCount=4 -Xms256m -Xmx768m -Djava.awt.headless=true \
  -Dtolglow.rehearsal.product="$product_sha" \
  -Dtolglow.rehearsal.afterglow="$afterglow_sha" \
  -Dtolglow.rehearsal.fixture="$fixture_sha" \
  -cp "$product/src:$product/src/shared:$classpath" \
  clojure.main rehearse.clj /tmp/same-beat-output.edn
```

The manual owner clock makes this test repeatable. It exercises scheduled commands and byte output. Deadline qualification needs a separate paced run.
