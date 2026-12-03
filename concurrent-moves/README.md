# Concurrent Studio goal moves

Two Chromium 156.0.8078.79 windows on Linux drove the optimized Studio and the real Jetty listener. The show owner used a single preview fixture, an injected output sink, and three goals seeded through `show/submit!`. Both builds completed with zero Studio and compute-worker warnings. The captures use a 1440 × 1000 viewport and show the Goals panel.

| Replay | Tolglow source | Held Move up released after Bridge moved to third | Final browser and owner state |
| --- | --- | --- | --- |
| [Baseline](baseline.json) | `1e83d87f81fa32bc649b531d4ae5630fae05504b` | HTTP 200. One click moved Bridge 3 → 1. | Bridge, Finale, Opening |
| [Position guard](candidate.json) | `6286a11435a8451fa566f9b1a6d76b289f9504b5` | HTTP 422 `agent-goal/stale`. Finale, Opening, Bridge and all projected goal fields stayed unchanged. | Refresh and retry moved Bridge 3 → 2. A fresh click then moved Bridge 2 → 1 while preserving a concurrent edit to Finale. Both ended at Bridge, edited Finale, Opening. |

Both replays used Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. The later integration merge `6a01c934fe7622d5a33162be685200579bbd94e0` retained both goal implementation files byte for byte. The captures were taken at the source pins in the table.

## Replay recipe

Create a separate Tolglow checkout for each row and set `AFTERGLOW_ROOT` to a checkout of the pinned Afterglow revision. Use Java 21, Leiningen, Node, Chromium and the project’s npm dependencies. Run these commands from each Tolglow checkout. Set `mode` to `candidate` for the position guard, or `baseline` for the earlier revision. Set `media` to the absolute path of this directory.

```sh
export AFTERGLOW_ROOT=/path/to/afterglow
export CHROMIUM_PATH=/usr/bin/chromium
mode=candidate
media=/path/to/concurrent-moves
npm ci
npm run studio:build
cp "$media/replay-goal-order.mjs" ./replay-goal-order.mjs
export PROOF_REVISION="$(git rev-parse HEAD)"
mkdir -p "target/goal-order-$mode"
lein with-profile +dev trampoline run -m clojure.main \
  "$media/replay-goal-order.clj" "$mode" "target/goal-order-$mode"
```

The replay holds the first window's real **Move up** POST at Bridge rank 2. The second window moves Finale from 3 → 2 and from 2 → 1 with Studio's controls. That pushes Bridge to rank 3 while its goal revision stays at 1. Release the first POST and check the response and projected order. In candidate mode, the script refreshes, retries **Move up**, then holds a fresh Bridge move while the second window saves Finale's text. It checks both the HTTP response and the rendered goal cards, and the launcher independently checks the owner after the browser closes.

- [Stale move refused](stale-move-refused.png)
- [Fresh move after another goal was edited](fresh-move-after-other-edit.png)
