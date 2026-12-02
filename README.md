# Perform timeline at a cancelled ramp

The browser opens the production Studio from a local Ring and Jetty host with a real state WebSocket. A captured-output owner advances a single synthetic wash at 120 BPM. The ramp starts at beat 4, would end at beat 12 and is stopped from the visible **Stop ramp** button at beat 6. The capture host ticks at 25 ms intervals and processes the Studio command at exactly 3000 ms. No physical lighting output is opened.

The checks compare the outlined and filled SVG endpoints in browser coordinates to the start, stop and playhead beats. The 44 px hit area at ±8 bars permits a Chromium touch tap beyond the shorter drawn curve. Both the running and stopped samples come from the owner used by the browser. The independent REPL fixture uses the same model, timing and ArtDMX capture sink.

| Build and curve | Graph endpoint | Captured dimmer | 16-bit ArtDMX word |
| --- | ---: | ---: | ---: |
| Baseline, linear | 100% | 25% | 16384 |
| Updated, linear | 25% | 25% | 16384 |
| Updated, ease-in | 6.25% | 6.25% | 4096 |

The updated browser rendered both ±2 bars and ±8 bars. At those zooms, the stopped span measured about 119 px and 30 px. The outlined and filled curves met the stop beat at both scales within 0.1 CSS px. The captured playback GIF uses seven Chromium stills at stepped musical positions. The comparison still and GIF crop the toolbar and Events lane at native geometry before any final resize.

The baseline is `e2fd3850167c3a1f65d58f094d48851a43c03103`. The updated production inputs are byte-identical between the built source and PR head `04e78675e17de9f7e5e4bc72f25fcc6817a9a2f1`. Its production Studio and compute worker built with zero warnings. The Studio CLJS suite passed 662 tests and 5,162 assertions. The paired Afterglow revision is `b80b3452`. Chromium used a 1440 × 900 viewport with touch emulation. The optional Room renderer logged one TypeError in the baseline and ease-in recordings with the synthetic dimmer-only fixture. The browser reports retain this log separately from the timeline checks.

## Reproduce

Install the repository's Java, Leiningen and Node dependencies. Set `TOLGLOW_ROOT` to a checkout containing the two revisions and `AFTERGLOW_ROOT` to the paired checkout. Make Chromium and Python with Pillow available. Set `CHROMIUM_PATH` if Chromium's executable is outside `/usr/bin/chromium`.

Run from this evidence directory. Each host takes one or more pairs of a fresh control directory and a fixture case ID. The browser test waits for the host's listening port and shuts the host down after each case.

```bash
bundle="$PWD"
scratch="$(mktemp -d)"
baseline=e2fd3850167c3a1f65d58f094d48851a43c03103
updated=04e78675e17de9f7e5e4bc72f25fcc6817a9a2f1

for revision in "$baseline" "$updated"; do
  repo="$scratch/$revision"
  mkdir -p "$repo"
  git -C "$TOLGLOW_ROOT" archive "$revision" project.clj package.json package-lock.json \
    shadow-cljs.edn dev js resources src | tar -xf - -C "$repo"
  (cd "$repo" && npm ci && npm run studio:build)
done

repo="$scratch/$baseline"
export PLAYWRIGHT_MODULE="$repo/node_modules/playwright-core"
bash "$bundle/run-host.sh" "$repo" "$bundle/fixture.clj" "$scratch/base" linear &
host=$!
node "$bundle/browser-capture.cjs" "$scratch/base" "$bundle/baseline-linear" linear "$baseline" baseline
wait "$host"

repo="$scratch/$updated"
export PLAYWRIGHT_MODULE="$repo/node_modules/playwright-core"
bash "$bundle/run-host.sh" "$repo" "$bundle/fixture.clj" \
  "$scratch/linear" linear "$scratch/ease-in" ease-in &
host=$!
node "$bundle/browser-capture.cjs" "$scratch/linear" "$bundle/fixed-linear" linear "$updated"
node "$bundle/browser-capture.cjs" "$scratch/ease-in" "$bundle/fixed-ease-in" ease-in "$updated"
wait "$host"

python3 "$bundle/render-media.py" "$bundle"
```
