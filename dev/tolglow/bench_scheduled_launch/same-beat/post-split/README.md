# Resolving a 64-cue agent launch request

Tolglow `1085ada0dbd9748c1b917595901201af9270153c` rebuilt the same cue-name candidates 64 times in a single scheduled request. Revision `a2f916a94fe5551b96098b68e94b661f730dc3cf` builds them once for that request. Both runs used Afterglow `66dde0b4e195f4138329d03d5c455d1dffe2c59f` and the same 2,048-pixel, 64-moving-head rig.

![Median caller CPU and allocation for 64 cue-name lookups](resolve-cue-ids.png)

## Isolated lookup

The same pre-normalized tool arguments named 64 **different** cues in an immutable show snapshot. The harness checks each resolved ID and the complete error list outside the measurement. It measures the public `resolve-tool` operation and the caller thread's allocated bytes and CPU time. The Java 21 JVM ran on four Linux CPUs with a 768 MiB heap. Each fresh process made 120 warmup pairs followed by 160 measured pairs, each pair containing one single-cue and one 64-cue call. Percentiles use nearest rank. MB denotes one million bytes.

| 64 cues per call | Before | With reuse | Before, repeated |
|---|---:|---:|---:|
| Median allocated | 13.34 MB | 2.41 MB | 13.34 MB |
| Median caller CPU | 11.79 ms | 1.92 ms | 8.47 ms |

The first mixed warmup gave the single-cue case a 0.36 ms median CPU time with reuse and 0.14 ms in both controls. See the single-cue follow-up below. [Comparison](comparison.tsv) · [First control](lookup-before.edn) · [Candidate](lookup-after.edn) · [Repeated control](lookup-before-repeat.edn)

## Single-cue follow-up

Four independent JVMs each warmed 2,500 single-cue calls and measured another 1,000, in candidate/control/control/candidate order. The candidate's two median CPU samples were 0.125 and 0.121 ms. The controls were 0.125 and 0.122 ms. Median allocation was 206,184 bytes with reuse and 211,320 bytes in the controls. The p95 CPU values were 0.246 and 0.317 ms on the candidate and 0.261 and 0.269 ms on the controls. The single-cue wall and CPU distributions overlap. [First candidate](single-1.edn) · [First control](single-2.edn) · [Second control](single-3.edn) · [Last candidate](single-4.edn)

## Timed owner rehearsal

Each arm made 120 public Clojure `dispatch-tool!` calls at different beats on a fresh, warmed show. Every call requested 64 agent launches and scheduled the same independent operator cue on its due beat. A single thread submitted the command, manually drove the owner tick, and read its receipt. The owner uses an in-memory DMX sink. This harness drives the logical timeline at 40 Hz and rebases its wall schedule after an overrun. Physical delivery and Studio drawing have separate benchmarks.

| Milliseconds | Before p50 | With reuse p50 | Before p99 | With reuse p99 |
|---|---:|---:|---:|---:|
| Event construction | 0.031 | 0.021 | 0.551 | 0.063 |
| Before entering submit | 18.85 | 1.53 | 135.47 | 5.88 |
| Enqueue | 0.075 | 0.061 | 4.25 | 0.26 |
| Owner tick during the post | 9.58 | 6.21 | 68.02 | 37.58 |
| Full scheduled post | 30.35 | 8.08 | 187.10 | 39.01 |

Before-submit includes benchmark hook installation, metadata, normalization, ID resolution and dispatch setup. The owner tick includes the commit, receipt delivery, sink and tail work. The after-tick interval includes the caller reading the receipt and restoring the benchmark hook. The raw rows also record the committed frame number and the runtime's later frame-work segment in milliseconds. That segment starts after message intake and ends before publication. Each sampled post and due tick verified a fresh consecutive frame at the sink and 18 universes. No sampled post or due tick compiled a program.

In the first control, the slowest post took 238.26 ms. That same row spent 220.82 ms before submit and 16.97 ms inside the tick. Marginal percentiles in the table describe different rows. The run with reuse had five full posts above 25 ms and one due tick above 25 ms. The control had 78 and 21. The two sequential trials had different system loads and warm state. The name resolver runs when posting. The due-tick comparison cannot establish a direct change to render cost. [Control with per-call timestamps](limit8.edn) · [Candidate with per-call timestamps](limit8-candidate.edn)

## Correctness

The independent resolver comparison checked the complete resolved data and ordered error messages in 14 cases, with 20 fixture assertions. Both versions produced the same 22,897 bytes (SHA-256 `f8cc521a1267cbb13a03050b5f7eb8864c1feab8d6049cfe4b09edc37eb8a4cf`). It covers ambiguous string/keyword IDs, numeric and case-sensitive names, tagged IDs after a collision disappears, stale observation bases, selectors and parameters with different scopes. [Resolver oracle](reference-oracle.clj) · [Expected output](reference-results.edn)

All 16 frames across five show configurations matched the prior ordered ArtDMX packet hashes. The 15 standard frame samples also matched packet counts, individual dimmers, operator RGBW values, pending events and history. The additional sample was the moved cue at beat six. Eight of 64 agent cues launched and 56 were refused. A refused move still fired at its original beat. [Complete candidate receipt](functional-candidate.edn) · [Capture comparison](compare-frames.clj)

## Reproduce

Use a checkout of this evidence branch, separate product checkouts of the revisions above, and the paired Afterglow checkout. Write output to a fresh directory. Resolve the classpath once in the evidence checkout with `AFTERGLOW_ROOT` set. Put each product's sources and resources at the front of its Java classpath.

```bash
evidence=$PWD
art="$evidence/dev/tolglow/bench_scheduled_launch/same-beat"
out=$(mktemp -d)
deps=$(lein with-profile +benchmark classpath | tr ':' '\n' | sed -n '/\.jar$/p' | paste -sd:)
run() {
  taskset -c 0-3 java -Djava.awt.headless=true -XX:ActiveProcessorCount=4 \
    -XX:+UseG1GC -Xms768m -Xmx768m \
    -Dtolglow.rehearsal.product="$(git -C "$product" rev-parse HEAD)" \
    -Dtolglow.rehearsal.afterglow="$(git -C "$AFTERGLOW_ROOT" rev-parse HEAD)" \
    -cp "$product/src:$product/src/shared:$product/resources:$AFTERGLOW_ROOT/src:$AFTERGLOW_ROOT/resources:$evidence/dev:$deps" \
    clojure.main "$@"
}
# Set before and after to the two local product checkouts.
for arm in before after; do
  if [ "$arm" = before ]; then product=$before; else product=$after; fi
  run "$art/post-split/lookup.clj" "$out/lookup-$arm.edn"
  run "$art/qualify.clj" split 8 120 "$out/limit8-$arm.edn"
  run "$art/qualify.clj" functional "$art/master.edn" "$out/functional-$arm.edn"
  run "$art/post-split/reference-oracle.clj" > "$out/reference-$arm.edn"
done
cmp "$out/reference-before.edn" "$out/reference-after.edn"
cmp "$art/post-split/reference-results.edn" "$out/reference-after.edn"
run "$art/post-split/compare-frames.clj" "$(git -C "$after" rev-parse HEAD)" \
  "$out/functional-before.edn" "$out/functional-after.edn"
run "$art/post-split/report-data.clj" \
  before "$out/lookup-before.edn" "$out/limit8-before.edn" \
  after "$out/lookup-after.edn" "$out/limit8-after.edn" > "$out/comparison.tsv"

n=0
for product in "$after" "$before" "$before" "$after"; do
  n=$((n + 1))
  run "$art/post-split/lookup.clj" "$out/single-$n.edn" single
done
```
