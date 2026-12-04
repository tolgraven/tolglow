# Room bloom comparison for #610

The tested five-level `BloomEffect` variant fails the matching requirement. It uses two fewer draws, but the fullscreen extraction and output increase covered pixels by 23.0%. In both Room frames it puts 20 extra SDR components at the ceiling, with a tighter halo and a brighter core. These are graphics command and readback observations from ANGLE SwiftShader on Chromium 156.0.8078.79.

| Fixed 288 × 168 linear scene input | Three r187 UnrealBloomPass | pmndrs 6.39.6 five-level ADD |
| --- | ---: | ---: |
| Draws | 13 | 11 |
| Sum of fullscreen target areas | 104,832 px | 128,970 px |
| Clear commands | 12 | 0 |
| 4–8 px impulse halo, mean linear red | 0.27858 | 0.27856 |
| 48–72 px impulse halo, mean linear red | 0.00338 | 0.00152 |
| Impulse peak linear red | 8.703 | 10.953 |
| Impulse alpha range with 0.31 input | 0.311–1.015 | 0.310 flat |
| Crossing scene SDR components at 255 | 41 | 61 |
| Moved heads, glass and plume SDR components at 255 | 49 | 69 |

The pinned package's eight-level topology submitted 17 draws in the same half-float additive adapter. The five-level sweep matched the nearest annulus of a 4 × 4, linear value 8 square with the same threshold 1.1 and smoothing .01. It explored five radii, then selected radius .65 and intensity 1.81355 using the remaining annuli. The 48–72 px halo remained 55% lower and integrated light outside 4 px remained 37% lower. Both rejected a below-threshold 4 × 4 highlight. A 1-pixel linear 1.8 highlight crossed the upstream full-resolution extraction threshold but fell below the stock threshold after half-resolution sampling.

The actual Room used mobile quality, 4× scene MSAA, a 97 × 57 fog raster, a 384 × 224 SDR panel raster, a fixed audience camera, exposure 1.1 and work light zero. The stills use the same per-frame input, fog, glass, tone mapping, FXAA and Film in each arm. The average absolute SDR RGB difference was 1.04 and 1.03 out of 255, with a maximum of 73 in both views. Both enabled variants produced above-diffuse-white RGB in the pre-tone-map RGBA16F readback. The candidate kept pre-tone-map alpha at 1.0 while stock rose to 1.56 in crossing haze. Presented alpha matched because Film writes 1. Stock repeats and the bloom-disabled arms matched exactly. Disabled bloom drew zero commands in either arm. Removing the candidate released all ten allocated scratch textures accounted for by Three.

A direct-canvas software test requested an HDR display and verified real RGBA16F extended drawing-buffer storage. The frozen crossing frame had 208 versus 248 RGB components above diffuse white, and a peak of 1.516 versus 1.579, with neither arm approaching the 4.0 shoulder ceiling. This checks the browser render path in an emulated session. Physical display presentation and luminance remain unmeasured. A dedicated browser worker rendered the frozen crossing scene on a real OffscreenCanvas and matched the direct SDR lane’s pixel-difference counts and ranges. This checks the worker-compatible `SceneRenderer` shader and resource path. Accepted bitmap cadence through the production proxy remains unmeasured.

[Crossing beams](crossing.png) · [Moved heads, glass and fresh plume](plume.png) · [Matched two-second replay](moving-plume.webm) · [Linear impulse readback](impulse.json) · [SDR Room readback](sdr.json) · [Extended canvas readback](hdr.json) · [OffscreenCanvas worker readback](worker.json) · [Other effects and physical benchmark design](review.md)

## Reproduce

Use the Tolglow checkout pinned below and its installed `three@0.187.0`, `esbuild` and `playwright-core`. The harness requires Chromium with SwiftShader for pixel reproduction. The optional software extended-canvas lane requires Chromium's WebGL drawing buffer storage/tone mapping features. `prototype.sh` exports only `js/preview` into a temporary Linux shared-memory directory and uses the existing Node dependencies. The script verifies the downloaded npm tarball against the pinned npm integrity before bundling. The harness captures only diagnostic images and readbacks. There is no application, runtime or output listener in the benchmark process.

```bash
npm --cache /tmp/room-bloom-610-npm pack postprocessing@6.39.6
export ROOM_SOURCE=/path/to/tolglow ROOM_DEPS=/path/to/tolglow/node_modules
export CHROMIUM_PATH=/usr/bin/chromium
ROOM_PROBE_MODE=impulse ./prototype.sh /tmp/room-bloom-610-impulse
ROOM_PROBE_MODE=sdr ROOM_BLOOM_SETTING='{"levels":5,"radius":0.65,"intensity":1.813548097886994}' \
  ./prototype.sh /tmp/room-bloom-610-sdr
ROOM_PROBE_MODE=clip ROOM_BLOOM_SETTING='{"levels":5,"radius":0.65,"intensity":1.813548097886994}' \
  ./prototype.sh /tmp/room-bloom-610-clip
ROOM_PROBE_MODE=hdr ROOM_BLOOM_SETTING='{"levels":5,"radius":0.65,"intensity":1.813548097886994}' \
  ./prototype.sh /tmp/room-bloom-610-hdr
ROOM_PROBE_MODE=worker ROOM_BLOOM_SETTING='{"levels":5,"radius":0.65,"intensity":1.813548097886994}' \
  ./prototype.sh /tmp/room-bloom-610-worker
```

Tolglow source revision `3cac2abef51b18dde1643a6b4105e9ff2c755b15`. The current renderer source matches the `904c9649` master check. An unlocked physical Apple GPU run with matched scene and display settings remains the qualification gate for a production change. [Issue #610](https://github.com/tolgraven/tolglow/issues/610) · [Bloom #535](https://github.com/tolgraven/tolglow/issues/535) · [Cadence #587](https://github.com/tolgraven/tolglow/issues/587)
