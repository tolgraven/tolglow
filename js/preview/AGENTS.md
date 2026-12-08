# Preview scene engine

Read docs/architecture/preview-scene-contract.md before changes. This is the one
specialized Three.js scene owner, not an alternative application UI. Re-frame
owns controls; committed JVM emitted output is authoritative.

- `index.js` selects the lifecycle boundary. `scene-renderer.js` is the single
  scene/target/postprocessing implementation for both execution environments.
- `worker-proxy.js` owns DOM input/camera and visibility; `worker.js` owns the
  OffscreenCanvas and all graphics work. Keep one state message in flight and
  replace pending snapshots. The hardware worker can retain two frames total.
  Await each GPU fence before publishing its bitmap. Same-show emitted output
  can update inputs to the next draw while that fence is pending. Drain before
  scene, control or viewport changes. Close rejected bitmaps, fence show/epoch
  changes and stop all worker resources on disposal.
- The first worker frame decides who presents. In Blink, where the browser
  supports it, the proxy then hands the visible canvas to the worker, which shows each
  completed bitmap itself and only reports it. No page task sits between a
  finished frame and the display, so a busy Studio thread cannot pace the room.
  WebKit keeps proxy presentation until it has its own qualification run.
  Otherwise the proxy presents one transferred bitmap at a time and acknowledges
  it. Never hand the canvas over before that first frame: startup failure must
  leave it usable by the shared main-thread capability fallback. A page video
  reader requests one fenced image at a time. An explicit draw requires its
  own frame, whose video image arrives with the worker's presentation report.
  Frame-numbered observation readers request a sample on demand; the worker
  pairs it with the fenced source image's identity before transferring that
  image. Observation requests never wait for page acknowledgement. On disposal
  the worker blanks the canvas and stays for the frame that commits it.
- In Blink the worker samples the display rate itself and uses the higher of its
  own and the proxy's sample; starved page callbacks only ever under-report.
  WebKit paces worker callbacks with a 15 ms timer, so elsewhere the proxy's
  sample is used alone. Unsupported worker callbacks must leave timer pacing.
- `render-quality.js` owns physical pixel budgets and asynchronous GPU measurements.
  `film.js` owns the display transform, image antialiasing and grain.
- `geometry.js`, `room.js`, `materials.js` own procedural geometry/materials.
- `math.js` is the explicit rig/output projection. Match CPU elevation/calibration
  and fixture rotation. Never invent light output when emitted-color is absent.
- `fog*` owns the fog field/pass. `room_renderer_fog_fixture_optics` is the sole
  renderer/fog owner; coordinate before starting any graphics edits.
- Through a plume, full lights (the prominence-ranked `fullLights` budget)
  keep the volumetric path: fog uses a spatial density field, opaque depth,
  light visibility, phase scattering and extinction. Zero fog leaves surfaces.
  "Through a plume" is every view ray that crosses the plume box
  (`VolumetricFog.marchBox()`): the cells more than `PLUME_DENSITY` above the
  room's even level, padded, with a `PLUME_FEATHER_M` cross-fade.
- Beam geometry (`beams.js`) is only ever a bounding volume: each covered pixel
  integrates the raymarch's own light model over its view ray's interval in
  the cone (#1531). It draws lights outside the full-light budget and every lit
  fixture in the low tier's non-raymarched haze. Operator decision on #782:
  measured on an M4 Pro, every forward SpotLight and raymarched fog light costs
  per covered pixel, so rigs beyond 8-16 lights showed no beam at all for the
  rest. The beams read the same density field and opaque depth, draw nothing at
  zero fog, and their floor/wall footprints come from `footprints.js`.
- A room whose fog is even (`VolumetricFog.even`) has nothing to march: there
  the same integral draws every beam, full lights included, with their shadow
  maps (`fog.path === 'haze'`). This extends the #782 rule, which forbade
  replacing a full light's volumetric beam with a cone that only resembled it.
  The condition that replaces it: `beam-match-browser.test.mjs` must hold the
  analytic beam to the march (air light within 8%, no visibly different
  pixels, shadows included). The same holds clear of a plume's box while one
  is in the room: those rays take a short march without lights and the same
  analytic beams, and the test holds that frame to a march of the whole room.
  Never replace a full light's marched beam on a ray through the plume box,
  and never with anything that test does not cover.
- Work light is an explicit preview-only setting and opens low (`WORK_LIGHT`):
  it lights the haze too, and a grey haze hides the beams. Display transforms
  are not lux calibration.
- Beams must read from every side. The side-on gain (`scatterPhaseGLSL`,
  `SCATTER_SIDE`) is one function used by the march and the analytic beams:
  change it in one place and never give either path a phase of its own. It
  is for narrow beams: it falls off with the cone's width (`SCATTER_NARROW_DEG`),
  because the full gain on washes near the camera whites the picture out.
- Procedural venue decoration is not a controlled fixture.
- Rebuild static geometry only for structural rig changes. Bound light/shadow,
  pixel, fog and texture budgets. Pause hidden/offscreen and dispose everything.
- `npm run preview:build` bundles to resources/studio/preview.js and
  preview-worker.js. Never hand-edit
  the generated bundle. Run Node projection tests and actual browser/canvas QA.
- Software GPU screenshots prove rendered appearance and shader execution only;
  retain physical mobile/GPU and photometric limits in documentation.
