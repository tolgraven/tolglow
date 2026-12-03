# Perform Timeline phone evidence

The stills and traces came from optimized Studio running against a preview-only show owner and a loopback WebSocket. The browser used Chromium 156.0.8078.79 on Linux with touch emulation at 320 and 390 CSS pixels. Physical iPad Safari remains open under [#646](https://github.com/tolgraven/tolglow/issues/646).

The full run recorded 21 visits across all eleven zoom levels at each phone width. Both zoom controls measured 44 × 44 CSS pixels, had accessible names, and remained hittable. The ruler stayed centred and the page, panel, and zoom label had zero horizontal overflow. At 320 pixels the timeline released its query while offscreen and kept the ±128-phrase window when it resumed. At 390 pixels the visible timeline showed Earlier sample during a socket disconnect, then kept ±8 bars and followed current show data once the stream returned. The GIF sequences three consecutive screenshots from a separate 390 px replay of that same disconnect. Each frame is a real capture and the dwell times are for readability.

- [Full phone range and reconnect trace](phone-range-and-reconnect.json)
- [Raw three-frame reconnect trace](visible-reconnect.json)
- [Master reproduction of the missing label](master-visible-disconnect.json)
- [Optimized assets used for capture](candidate-assets.sha256)

## Replay

Use Node and npm, JDK 21, Leiningen 2.13.1 or later, and Chromium. Install the Playwright browser with `npm exec -- playwright-core install chromium` or set `CHROMIUM_PATH` to an existing Chromium executable. Running the following from a parent directory creates an isolated preview show with a synthetic transport. It captures the actual Studio page and its WebSocket requests.

```bash
git clone https://github.com/tolgraven/tolglow.git
git -C tolglow fetch origin d79bd9ee4e55d2ff6951b30e60a097fe0b2d4852
git -C tolglow switch --detach d79bd9ee4e55d2ff6951b30e60a097fe0b2d4852
git clone https://github.com/tolgraven/afterglow.git
git -C afterglow switch --detach e2f156be55e72c87d91221ce38dd0ace3ad51dbd
git clone --single-branch --branch media/studio-timeline-touch-1074 \
  https://github.com/tolgraven/tolglow.git timeline-touch-evidence
(
  cd tolglow
  export AFTERGLOW_ROOT="$(cd ../afterglow && pwd)"
  npm ci
  npm run studio:build
  npm exec -- playwright-core install chromium
)
bash timeline-touch-evidence/replay.sh tolglow afterglow timeline-touch-output
```

To capture only the connected, offline and resumed 390 px screens:

```bash
TIMELINE_TOUCH_WIDTH=390 TIMELINE_TOUCH_FOLLOW_ONLY=1 \
  bash timeline-touch-evidence/replay.sh tolglow afterglow timeline-reconnect-output
```

To assemble those captured stages with ImageMagick:

```bash
convert -loop 0 -delay 120 timeline-reconnect-output/390-visible-connected.png \
  -delay 165 timeline-reconnect-output/390-visible-offline.png \
  -delay 135 timeline-reconnect-output/390-visible-reconnected.png \
  390-timeline-reconnect.gif
```
