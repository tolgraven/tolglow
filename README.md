# Returning to Room after adjusting Tint

Touching Tint on the Push opens its palette. Releasing the encoder should reveal the current show and any other controls still held. This comparison replays the same 25 immutable display views on the production 960 × 160 capture route in two separate Chromium processes. The views came from the actual virtual MIDI projection and a disconnected show.

| Full PNG capture | Master 053c8103 | Candidate 7e227d2a |
| --- | ---: | ---: |
| First Room, one sample | 4.64 s | 4.62 s |
| Return after Tint, four visits | 3.68–4.20 s | 152–180 ms |
| New GPU contexts across the four returns | 4 | 0 |
| Room draws during all twelve palette captures | 0 | 0 |

The candidate keeps the existing Room renderer for up to 30 seconds. All four returns presented the current fixture frame in the retained context, including the held Level readout. The separate checks observed disposal on show epoch replacement, document hide, return to Parameters and expiry during an open palette. The candidate passed all 150 capture checks. The baseline passed its 50 checks. Both browser consoles were clean.

Eighteen of 25 images matched exactly, including all twelve color palettes. Seven Room images had small differences when the candidate continued the existing visual scene. Across those images, mean absolute RGB differences were 0.08–0.24 on the 0–255 scale. The largest single-channel difference was 32. The three stills and GIF show the candidate framebuffer. The GIF is paced for inspection.

Tolglow candidate `7e227d2aa87d2b6061b79007604603cafd84212b`, master `053c8103f3fd6df5b35e3803f416588640b236f4`, Afterglow `dde534b4618eab0747e04ef53177df9b087c9127`. The candidate's Studio release compiled with zero warnings. Tests used Chromium 156.0.8078.79 with SwiftShader on Linux, one browser and one page per arm. No physical device participated.

Build with `npm ci` and `npm run studio:build` on each revision, and serve the regular Studio `/push-display` route on loopback. Use the included [frozen views](views.json) with [the capture script](replay.cjs). Pass `--repo`, `--url`, `--chromium`, `--input`, and a separate `--out` directory for each run. Both arms used `--visits 4 --palette-frames 3 --swiftshader --no-sandbox` in the isolated cloud executor. Add `--reference <baseline-output>/receipt.json --expect-parked --verify-hidden-teardown --verify-expiry --verify-owner-change` in the candidate arm. [Master results](baseline.json) · [Candidate results](candidate.json)
