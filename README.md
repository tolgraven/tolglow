# Diffuser preview after a live repatch

Studio at `48c1ed75fc1ad3d3c52f852f3e5fa65dbbd6c53a` ran with Afterglow `60eb97c55751eef2d6414aec282dda9fd2c318aa`. These checks used headless Chromium on Linux, a loopback show and in-memory output.

![Ordinary projection and full diffuser output on the same frame](comparison.png)

The direct WebGL renderer and OffscreenCanvas worker reproduced the full 173-pixel reference image at every pixel. Three packed frames matched the archived Transit data and ArtDMX packet digests. The still and animated comparison also matched the original capture byte for byte. [Original fixture and replay](https://github.com/tolgraven/tolglow/tree/73b1820d8dd8b397832963af66018be388e7fdf8/review/room-diffusers-954)

![Comparison across captured frames](comparison.gif)

## Repatch with an unsaved edit

The first editor kept an unsaved draft with three pixels on fixture A and two on B. A second browser saved two on A and three on B. The old A2 previously borrowed B0's blue. After the fix the missing A2 stayed dark, B0 stayed blue, and all 142 draft slots remained addressable. A lit head beyond the 128 general inspection rows kept its color. [Real two-editor capture](rig/live-repatch-result.json)

Use clean checkouts at the commits above. From Tolglow, set `AFTERGLOW_ROOT` to the paired Afterglow checkout, install the project's Leiningen and npm dependencies, and run `npm run studio:build`. From that directory run `sha256sum -c /path/to/asset-checksums.txt` and `bash /path/to/rig/replay.sh /path/to/fresh-results`. The harness requires Chromium, jq and the project's Playwright runtime. It starts and stops its own loopback show.

## Detached Perform

A separate Perform window kept the Room pixel feed when the opener was hidden. Hiding the popup withdrew the feed, showing it reacquired the feed, and closing it removed the demand. The actual browser and show exchanged updates over a socket. The test simulated the documents' hidden states because headless Chromium keeps both windows visible. The run also checked that a saved recording appeared in the popup, with one list refresh at save completion and no status polling. [Socket assertions](popup/browser-report.json)

![Room in detached Perform](popup/room-in-detached-perform.png)

One viewport case remains open. At scroll top the canvas began 1,174.5 pixels down in an 860-pixel-high popup. The popup kept its pixel feed even though the canvas was outside the viewport. This was visible with the opener hidden. The hardware foreground timing comparison is tracked separately. [Physical display qualification](https://github.com/tolgraven/tolglow/issues/954)

To repeat the popup replay from the built Tolglow checkout, run `bash /path/to/popup/run-loopback.sh 0 /path/to/new-controls /path/to/new-results`. The harness uses loopback and captured output. The source and WebGL checks used Linux Chromium. Normal GPU hardware and foreground cadence have separate acceptance criteria.
