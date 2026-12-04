# Forward reconciliation of the Studio Room diffuser stream

Tolglow candidate `b30991b128d389dcf534137a2707c67082c3e9f7` joins the previous
draft head `48c1ed75fc1ad3d3c52f852f3e5fa65dbbd6c53a` to master
`3cac2abef51b18dde1643a6b4105e9ff2c755b15`. The paired Afterglow source
is `3895916f043771ccb8765b3af5167b30acf510ee`.

The capture fixture emits 173 independently lit pixels across a 93-pixel
path and an 80-pixel serpentine grid. Its archived ordinary projection and
paired reference are in the [replay archive](https://github.com/tolgraven/tolglow/tree/73b1820d8dd8b397832963af66018be388e7fdf8/review/room-diffusers-954).
The detached-window test uses actual scroll and viewport geometry. It
supplies document visibility events explicitly to model the hidden opener and
hidden popup in headless Chromium. The servers bind to loopback and use
capture sinks for output.

## Reproduction

Use OpenJDK 21, Leiningen, Node, Chromium, Python with Pillow, and `jq`.
From the candidate Tolglow checkout set `AFTERGLOW_ROOT` to the paired fork,
`QA_DIR` to this directory, and `ARCHIVE` to the original replay fixture
directory. Set `CHROMIUM_PATH` if Chromium is installed outside
`/usr/bin/chromium`.

```sh
report=$(mktemp -d)
npm ci
npm run studio:test
npm run studio:build
git diff --exit-code HEAD -- resources/studio/airplay.js resources/studio/preview.js resources/studio/preview-worker.js
node --test --test-concurrency=1 test/js/preview/{pixel-frame,preview-activity,worker}.test.mjs
lein run -m clojure.main "$QA_DIR/lease-and-capture.clj" "$ARCHIVE/projection_replay.clj" "$report/candidate.json"
TOL954_TIMING=0 TOL954_HEADFUL=0 node "$QA_DIR/browser_qa.mjs" "$PWD" "$report/candidate.json" "$ARCHIVE/baseline.json" "$report"
cp "$QA_DIR/compare_canvases.py" "$report/"
python3 "$report/compare_canvases.py"
bash "$QA_DIR/popup/run-loopback.sh" 0 "$report/popup-controls" "$report/popup"
bash "$QA_DIR/rig/run-live-repatch.sh" "$report/rig"
```

The physical foreground timing comparison on Naut is tracked separately in
[#954](https://github.com/tolgraven/tolglow/issues/954).

## Results

- The optimized Studio build reproduced all three tracked preview assets.
  Studio passed 783 tests and 6,064 assertions. The ten focused Node tests
  included the actual Chromium worker and its fallback.
- Two JVM tests and 14 assertions checked the actual Jetty Transit lease and
  slot spelling. All three committed 173-slot frames matched the archived
  Transit wire samples and ArtDMX digests.
- The direct and worker images both matched the complete map reference pixel
  for pixel. The worker presented the next hard cut after resume.
- In the detached popup, the visible document's Room canvas spanned
  y = 4526.94–4806.94 CSS px in a 680 px viewport at scroll top. Room
  activity and its packed lease were suspended there. Scrolling the canvas
  into view acquired the lease, scrolling away released it, and scrolling
  back reacquired it while the opener remained hidden. The popup passed all
  six checks.
- In the two-editor replay, the unsaved rig kept all 142 draft pixels and
  retained its fixture IDs across a same-count repatch. A2 stayed dark,
  B0 retained blue, and a lit fixture outside the 128 general inspection
  rows retained its output.
