# Measuring distributed shader output

The proof show patches 64 RGBW moving heads across two Art-Net universes. Eighteen persistent cues write color, dimmer, focus and a world-space aim vector. The cue at the highest priority changes its swatch and aim, fades to half opacity to expose the underlying layer, and ends. A second CPU show receives the same commands. The UDP receiver checks both complete 512-byte universes against the CPU show’s ordered transitions, including the presentation scheduler’s idle bytes before its first render. A partial sequence is reported separately and checked against the CPU bytes received for that universe.

## Enable workers in a show

Set `:compute-backend :distributed` in the `:show` map. The GPU allocation is a portion of each show frame. For a 40 Hz show, `:gpu-budget-ms 12` leaves 13 ms of its nominal 25 ms frame for other work. The host can render locally when a worker is late or absent. Set `TOLGLOW_COMPUTE_TOKEN` in the host environment to a separate random secret, for example the output of `openssl rand -hex 32`. The host accepts 24–1,024 characters. A show file can move between hosts without carrying this credential.

On a remote device, open the authenticated Studio HTTPS origin and choose **Connections → Contribute this GPU**. Enter the compute token. The client first compiles and reads back a calibration shader. When it succeeds, the host can send eligible fixture groups. The panel reports results sent and fixture rows rendered by this worker. Host-accepted results and deadline misses are measured separately. Leaving the pool, closing the tab, or hiding it releases its GPU context and socket. Thermal throttling and background suspension depend on the browser and device.

## Two local workers

Use the paired Afterglow source with distributed compute, Linux Chromium and Node. From Tolglow:

```sh
export AFTERGLOW_ROOT=/path/to/afterglow
export TOLGLOW_COMPUTE_TOKEN="$(openssl rand -hex 32)"
npm ci
npm run studio:build
lein run -m tolglow.qa.distributed-render /tmp/lighting-proof /usr/bin/chromium 40 18
```

The last two arguments set the show frame rate and the entire frame’s GPU budget in milliseconds. The Ring listener, Art-Net socket and temporary browser profiles are local to this run. Each Chromium process opens the production Connections panel, enters its token, explicitly enrolls, and renders in a dedicated WebGL2 worker. The test intercepts one outgoing readback and closes that socket while its job is leased. The host must complete the frame locally, continue with the remaining worker, and introduce no extra DMX transition.

Each run writes a unique directory. `host.json` records complete and partial frames, the number of input and output groups at the frame renderer, elapsed time from cue launch to the first accepted remote frame, end-to-end successful evaluation samples, CPU fallbacks and pool misses. `browser.json` records observed compiler acknowledgments, retained program IDs, results and the forced disconnect for each client. A client counts a result even when the host has already discarded it for missing its deadline. `connections.png` shows the surviving client. A comparison failure leaves the actual and expected transitions in `capture.edn`.

Recorded results: [#1238](https://github.com/tolgraven/tolglow/issues/1238). Post new runs there as comments.

## Full iOS or iPadOS app on the local network

To measure the radio, WKWebView, and device GPU path separately, configure the existing [authenticated Studio HTTPS reverse proxy](../studio-ui.md#connecting-an-ipad). Keep the listener on loopback. Set `TOLGLOW_COMPUTE_QA_ORIGIN` to its public HTTPS origin, optionally set `TOLGLOW_COMPUTE_QA_PORT` to its local upstream port (default 8500), and configure both the Studio sign-in token and compute token outside the show file.

```sh
lein run -m tolglow.qa.distributed-render /tmp/lighting-full-app nearby 40 18
```

Open that origin in the full app’s Studio tab, sign in, and use **Connections → Contribute this GPU**. Keep the app in the foreground. This run waits for one operator-enrolled worker, exercises the same cue edits and validates the physical byte stream. It records `clients: operator-enrolled-full-app` for this operator-selected path. Record device model, OS version and network conditions alongside its output. The sensor-only App Clip does not enroll. Local browser measurements below cover the Linux software rendering path. Physical Apple device and wireless results remain unmeasured.

## Desktop OpenGL baseline

For a Linux Mesa software run, start Xvfb and select its display, or run with xvfb-run:

```sh
LIBGL_ALWAYS_SOFTWARE=1 xvfb-run -a \
  lein with-profile +native-gpu run -m compute.native-fusion /tmp/native-fusion.json 60
```

This measurement removes WebSockets, independent output cadence and browser scheduling. Both paths use Afterglow’s native transform-feedback sessions, fixture calibration and DMX packing. Each sample updates parameters on every layer. Every DMX byte from both GPU paths must equal the original CPU reference in both universes. The latest layer is half-opaque, so the prior layer contributes to the result. Timings include preparing the chain on the first sample, resolving native fields and packing DMX. Session creation and initial setup of the original expression descriptions precede the timed samples.

## Full-app audience GPU verification

Use the `guest` target to reproduce the audience worker shader and host verification path on a single computer. It starts the private Ring listener, two independent Chromium GPU processes with the exact JavaScript bundle shipped in the full iOS app, a stage-side socket per participant, and the same two-universe Art-Net/CPU comparison. Only the stage processes hold the guest-bridge credential. The host accepts it on a direct loopback socket. Operator sessions can use authenticated HTTPS; the configured proxy and forwarded requests are ineligible for stage admission. Each GPU must pass its bundled calibration shader and receive jobs under the stage's verification policy. During an outstanding job the first guest closes its socket. The remaining guest then receives independently recomputed full verification on the host.

```sh
export TOLGLOW_AUDIENCE_COMPUTE_TOKEN="$(openssl rand -hex 32)"
export TOLGLOW_AUDIENCE_VERIFICATION=redundant
lein run -m tolglow.qa.distributed-render /tmp/lighting-audience guest 40 18
```

Use Node 24, Chromium and the paired sources described above. If testing before the full-app and host branches are assembled, set `TOLGLOW_GUEST_BUNDLE` to the full path to `native/AudienceCompute/Phone/audience-compute.js` in the native checkout. Set `TOLGLOW_QA_CHROMIUM` for a different Chromium executable. To exercise the default all-rows policy, unset `TOLGLOW_AUDIENCE_VERIFICATION`. The fixture has 64 rows, so the report distinguishes a reference computation on one sentinel row from a full assigned slice. It counts a slice when the host verifies it, even if the deadline expires before publication. The pool's completed count tracks results returned before the deadline. The trace records the baseline when membership drops to one and requires fresh full-slice verifications from the surviving participant.

For a physical Apple radio trial, use the `audience` target on a Mac. It binds the fixed loopback port used by the audience bridge. Give the bridge the same stage compute credential, open the room by QR in the full app on two independently paired phones, and choose **Share GPU with this stage** on each. When the harness prompts, stop GPU sharing on one participant. Keep the other in the foreground through the final swatch. The result records `clients: two-stage-admitted-full-app-phones`, the verification counts, captured output, and shader timing. Record both phone models, OS versions, battery/thermal conditions and the bridge's measured round-trip time and bytes per second alongside it.

```sh
lein run -m tolglow.qa.distributed-render /tmp/lighting-audience-phones audience 40 18
```

The Linux bundle harness covers application shaders, admission, independent verification, fallback and output delivery. The Apple trial additionally covers the QR/BLE grant, native encrypted connection, Wi-Fi or peer radio, WebKit, device GPU and sustained availability.
