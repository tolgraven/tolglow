# Canonical rig observations on Tolglow #1125

Tolglow revision `0e259692f0d2039aceb09b978ff8d5101811f707`, paired Afterglow `b191f62a1a4f48bf97af9c85d461fa2254aa32e6`, Java 21.0.13 and Chromium 156.0.8078.79.

- `canonical-receipts.json` records the actual rig pages, accepted owner targets and heads emitting above 1/255 in the committed output. Each set of emitting head IDs matches the corresponding observed `front.wash` members. The active fixture IDs belong to the public canonical definitions. The descriptor distance table matches the earlier [six-rig qualification](https://github.com/tolgraven/tolglow/issues/858#issuecomment-7390750484).
- `browser-report.json` records the browser and REPL round trip, including the changed rig digest and HTTP 409 for the expired page. The served Studio main bundle matched the freshly optimized build. `canonical-rig-studio.png` shows the pre-edit `front.wash` role in the Studio snapshot.
- `tokenizer-report.json` reports both checksum-pinned Qwen pilots on seven wire documents. Reproduce the trace with the [existing qualification harness](https://github.com/tolgraven/tolglow/tree/eedc35db730c866851a992197b627b5be22bc136/docs/benchmarks/agent-observation-tokenizers) against this product revision.

The JVM regressions are in `tolglow.agent-observation-test`. Run them with `lein test tolglow.agent-observation-test` and `AFTERGLOW_ROOT` pointing to the paired revision. The browser and launch checks used the real show owner and an in-memory DMX sink.
