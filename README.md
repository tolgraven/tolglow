# Same-show Room reload qualification

This follow-up to [Tolglow #550](https://github.com/tolgraven/tolglow/issues/550) exercises the release Room at `2801f5e5e4d02c0792959f1ecf0ae061ea03120d`. The November probe used a different show ID for its retained-context control. Here each measured Room reopens the same byte-identical saved projection under the same show ID and runtime ID at epoch 2. The browser receives a projection from a local file served over loopback. The real JVM checkpoint round-trip is covered in a separate smoke test.

Three rotated comparisons used independent Chromium 156 browser launches on Linux with ANGLE SwiftShader, the GPU shader disk cache disabled, one worker-owned WebGL2 context per launch, reduced motion, eight fixtures, fixed light output, Auto/Low, one shadow and a 480 × 270 display. The first result is the worker bitmap actually presented on the DOM canvas for the requested identity and frame. The probe records its timestamp before reading pixels from the canvas. Each first epoch-2 RGB image had SHA-256 `1f8ef13bac968fe425d2f863544711d0359c5591ee32e5765c1fccfcc10246b0`, including a control with the unmodified release worker. [November report](https://github.com/tolgraven/tolglow/tree/c9920ddb13f2a722ac69edf89455afb2d3458b81/room-shader-550) · [Raw December measurements](raw.json)

![The first accepted canvas after an unchanged reload in fresh, saved-GLSL and retained-context runs, followed by a blue cue in the retained Room](same-show.png)

| Median stage | Fresh Room | Fresh Room with saved GLSL | Settled Room, same show |
| --- | ---: | ---: | ---: |
| Fetch and check experimental plan | — | 181.7 ms | — |
| Assemble GLSL | 132.6 ms | 0 ms | 0 ms |
| Source lookup | — | 14.2 ms | — |
| Submit WebGL compile/link calls | 40.3 ms | 33.1 ms | 0 ms |
| First program use, including deferred work | 2,382.9 ms | 3,343.2 ms | 0 ms |
| GPU fence for accepted frame | 6,218.9 ms | 9,496.1 ms | 581.4 ms |
| First accepted epoch-2 image | **11,000 ms** | **16,555 ms** | **625 ms** |

First accepted image ranged from 7.85 to 12.98 seconds fresh, 11.77 to 16.88 seconds with saved GLSL, and 0.59 to 1.40 seconds retained. Saved GLSL reused 29 of 29 assembled variants. Both fresh contexts still created and linked 29 programs. Retaining the settled renderer added zero programs and kept all 23 live programs across the epoch transition. The one cue-output control changed the actual pixels at frame 3 in the same epoch and took 1,077 ms fresh and 721 ms retained. These are individual browser observations.

Cold timing starts before module import and includes the projection file read. Retained timing starts before rereading the projection file after two additional settling draws, with the worker and context already settled. Phase timers can overlap. WebGL submission and first-use times are browser observations. They cannot isolate driver compile time. The fence includes drawing. These figures characterize this software path and workload. Coverage ends at canvas presentation and excludes Studio mounting and browser-to-display latency, JVM checkpoint time, WKWebView, Apple GPU and Metal.

## Cache identity and fallback

The experimental probe fingerprints the pinned renderer sources, built preview and worker, and Three.js bytes. Variant admission uses effective compiler parameters, ordered defines and the complete vertex and fragment stage inputs after the material hook. Context-local shader IDs, uniform values and the parallel-compile extension do not select GLSL. Tests changed precision, color space, GLSL version, effective capability, light/shadow count, define order and source. Unsupported parameters miss and use fresh assembly. Fresh GPU programs remain local to their contexts.

A real defect in the November prototype let malformed entries throw at startup and accepted edited assembled shader text if the original stage strings still matched. This harness bounds the input to 4 MiB and 128 variants, validates the structure, and checks the bytes against a digest supplied separately by the trusted experiment runner. Saves and imports are outside that trust boundary. A digest supplied by an imported document cannot establish source provenance. The browser controls cover a missing plan, invalid JSON, a malformed entry, an older build and altered output GLSL. Each case used fresh source and rendered the unchanged pixels. Switching from Auto/Low to Mobile reused 21 of 30 variants. Replacing the eight moving heads with three PAR fixtures at Auto/Low reused 22 of 29. The generated variants filled each miss and the accepted image in each changed case matched its independent fresh render. The trusted payload was 1,617,884 bytes or 243,972 bytes gzip. [Plan reader](plan.mjs) · [Regression tests](plan.test.mjs)

## Production path

A Room already mounted in Studio receives the updated projection on the same engine. The worker proxy clears a changed runtime/show/epoch identity and discards obsolete bitmaps. Unmount disposes the worker and its context. The saved show format carries the domain model and last frame output. The Room's production WebGL worker currently creates its own shaders on a fresh context. The native Studio hosts the Room in WKWebView. [Room mount and updates](https://github.com/tolgraven/tolglow/blob/2801f5e5e4d02c0792959f1ecf0ae061ea03120d/src/studio/tolglow/studio/interop.cljs#L321-L402) · [Frame identity gate](https://github.com/tolgraven/tolglow/blob/2801f5e5e4d02c0792959f1ecf0ae061ea03120d/js/preview/presentation.js#L1-L9) · [Checkpoint capture](https://github.com/tolgraven/tolglow/blob/2801f5e5e4d02c0792959f1ecf0ae061ea03120d/src/tolglow/show.clj#L6312-L6322)

The real loopback Ring smoke used `show/save-show!` and `POST /api/show/checkpoints/restore` with the injected blank preview sink. The named checkpoint restored all eight fixtures and the same rig, runtime and show ID, moved from epoch 0 to 1 and kept the original 16,577-byte checkpoint unchanged. Its top-level fields were `frame-output`, `model` and `schema-version`. This checks save compatibility independent of the browser timing. The two production transport tests also passed, including stale epoch rejection and closing every rejected bitmap. [Ring receipt](checkpoint.json) · [Transport test receipt](production-transport.log)

The acceptance step on the target hardware is to measure the first accepted current-epoch image and first cue response for a new Room, a Room kept open across an unchanged restore, and an experimentally prewarmed fresh Room. A native Metal renderer and a compatible device-local archive require separate qualification.

## Reproduce

Use the pinned checkout, cached esbuild 0.28.2 and Three.js r187 dependencies, Node 24, Python Playwright and Pillow, and installed Chromium. Use a fresh scratch directory. The runner instruments only an exported copy of the pinned worker, serves an unmodified release-worker control and owns its loopback server.

```sh
node --test plan.test.mjs
scratch=$(mktemp -d)
node build.mjs /path/to/tolglow /path/to/node_modules "$scratch"
python measure.py "$scratch/www" "$scratch/capture" --pairs 3
python contact_sheet.py "$scratch/capture" "$scratch/same-show.png"
```

Run the Ring smoke from the pinned Tolglow checkout with Afterglow `6545eb4569af7c72910a4476627d8614b8c4ba4b` and the project's JVM classpath. The captured run used cached dependencies with sources from both pinned commits. Supply a disposable output directory because the smoke writes its own named save.

```sh
AFTERGLOW_ROOT=/path/to/pinned/afterglow lein run -m clojure.main /path/to/checkpoint.clj "$(mktemp -d)"
```
