# Studio Room diffuser stream replay

Baseline Tolglow `d289976648c90515ef3bf44486e11a18a0f62f31`. Draft source `943554cb468efe81d79cb5e9ce6e76354f8cd53c`. Both use paired Afterglow `7cb560a92686aab8e034f15b3aa77c69efe76ddf`.

The fixture gives 93 linear path pixels and 80 serpentine grid pixels independent colours and patched shutters. Afterglow resolves rich and compact frames from the same assignments. The host then runs the actual committed projection. All 173 pixels emit and the ordered universe byte digests match between the rich and compact results and across the two code revisions. The ordinary projection contains 128 rows. The new lease carries all 173 pixels in two typed arrays. `baseline.json` and `candidate.json` contain the captured projections and reference rows.

## Reproduction

Start with isolated checkouts for the two Tolglow revisions and one paired Afterglow checkout. Use OpenJDK 21, real Leiningen and the repository's pinned Node dependencies. Point `EVIDENCE` and `AFTERGLOW_ROOT` to absolute paths. From each Tolglow checkout, emit the corresponding input file.

```bash
# Baseline checkout
lein run -m clojure.main "$EVIDENCE/projection_replay.clj" "$EVIDENCE/baseline.json"

# Draft checkout
lein run -m clojure.main "$EVIDENCE/projection_replay.clj" "$EVIDENCE/candidate.json"
lein test :only tolglow.studio.state-stream-test/the-room-leases-a-packed-window-from-the-committed-pixel-frame tolglow.studio.state-stream-test/packed-slots-match-the-browser-spelling-and-refuse-unknown-indices
npm ci
npm run preview:build
cp "$EVIDENCE/browser_qa.mjs" .tol954-browser-qa.mjs
node .tol954-browser-qa.mjs "$PWD" "$EVIDENCE/candidate.json" "$EVIDENCE/baseline.json" "$EVIDENCE"
python3 "$EVIDENCE/compare_canvases.py"
```

The WebSocket test exercises an actual accepted cue and the visible Room query through Jetty and Transit. The Chromium replay consumes the JVM's exact typed Transit payload in the production preview bundles. Direct and OffscreenCanvas worker images match the full 173-row map reference pixel for pixel at 720×420 under SwiftShader. In the worker an update transfers two owned 2,768-byte buffers with zero diffuser fixture maps. The retained original survives hide and resume. The changed shutter snaps and an adjacent unchanged shutter blends. The resumed hard-cut image uses a different captured frame. The PNG and GIF add labels outside the browser canvases.

## Naut timing handoff

Use the same candidate checkout, asset build, captured frame inputs and page on the selected foreground display. Keep the viewport, display refresh, display scaling and Room quality identical across the three worker arms. Use SDR so the test exercises the worker presentation path. Record those conditions and the actual GPU renderer with the receipts.

```bash
mkdir -p "$EVIDENCE/naut"
CHROMIUM_PATH='/Applications/Google Chrome.app/Contents/MacOS/Google Chrome' \
TOL954_TIMING=1 TOL954_HEADFUL=1 TOL954_QUALITY=desktop TOL954_SAMPLES=280 \
node .tol954-browser-qa.mjs "$PWD" "$EVIDENCE/candidate.json" "$EVIDENCE/baseline.json" "$EVIDENCE/naut"
python3 "$EVIDENCE/summarize_timing.py" "$EVIDENCE/naut/timing.json"
```

Timing mode warms up each arm and feeds it the same 40 Hz committed-frame replay. It records main-thread preparation, the `postMessage` call, transferable bytes, remaining fixture rows, accepted presentation intervals and distinct source frames. The ordinary arm shows the original limit. The complete-map worker is the content-equivalent comparator for the packed arm. The accepted frames describe canvas presentation. They carry no physical scanout claim. The timing replay uses stored frames and opens only a loopback HTTP listener.

The exact draft passed two JVM tests and 14 assertions, including the production Jetty lease, and spacing across 897 Clojure files. The unchanged CLJS and preview sources passed 731 Studio tests with 5,680 assertions and nine focused Node tests. The Linux timing harness smoke drained its final frame in all three modes. Its short software-rendered run provides functional evidence for the harness.
