# Replacing the WebGL preview with a Unity or Unreal WASM build

Research for [#947](https://github.com/tolgraven/tolglow/issues/947). The
question: would Unity, Unreal Engine or a similar engine, compiled to
WebAssembly, be better optimized than the hand-written WebGL2 preview and so
be worth running instead?

This is a research record. It changes no production code and contains no new
measurements. Claims about engine capabilities come from the engines' public
documentation as understood at the time of writing; they are marked
**verify** where a spike must confirm them before anyone relies on them.

## Answer

1. **Do not switch.** An engine does not make this workload faster, because
   the workload is unusual: one full-screen fragment shader that ray marches a
   finite room with cone illumination and volumetric fog, driven by resolved
   output values. A general engine's strengths (culling, batching, LOD,
   skeletal animation, physics, baked lighting, asset streaming) do not apply
   to it. Its renderer would still end up executing the same custom shader
   through the same browser GL/WebGL2 or WebGPU path, with a runtime on top.
2. **The preview is not on the show's critical path.** Afterglow's host owns
   frame timing, GPU solving and output. A slow preview costs browser frame
   rate only ([rendering](../architecture/rendering.md)). Faster preview does
   not move DMX deadlines, so "better optimized" has little to buy on the
   lighting side.
3. **The integration cost is large and recurring.** The preview shares DOM
   widgets, a re-frame projection, a worker, a display clock and pop-out
   windows ([Studio UI](../studio-ui.md)). A Unity or Unreal player is its own
   engine, main loop, input layer and memory arena. Each of those would need a
   bridge, and each bridge is a place to lose a frame or a gesture.
4. **Target platforms are the deciding constraint.** Studio must work on iPad
   Safari. Unreal has no supported web target (**verify** current status).
   Unity's Web platform has had limited or evolving mobile browser support
   and an experimental WebGPU path (**verify** against the Unity version a
   spike would use). Either would put the most important client on the least
   supported path.
5. **Revisit only on evidence.** The triggers and the spike that would test
   them are specified below. Without a trigger, improve the existing renderer
   first. The cheaper options are listed under
   [What to do instead](#what-to-do-instead).

## What the preview is today

| Property | Current value | Source |
| --- | --- | --- |
| Renderer | Three.js `0.187.0` over WebGL2, authored in `js/preview/` (about 6,500 lines across the module) | `package.json`, `js/preview/` |
| Core pass | One fragment shader ray marches the room, surfaces, fixture bodies, cones, attenuation and fog | [Studio UI](../studio-ui.md) |
| Inputs | `output.values[fixture-id].emitted-color`, positions and pan/tilt; never invented from cue state | [Studio UI](../studio-ui.md) |
| Hosting | One engine, one worker, one GL context; pop-out windows each load their own module and canvas | [Studio UI](../studio-ui.md) |
| Authority | The JVM host. A tab may throttle, suspend or lose its context without affecting output | [rendering](../architecture/rendering.md) |
| Fidelity | Tone mapped for display, not photometrically calibrated | [Studio UI](../studio-ui.md) |

Because the preview draws what the host already computed, its work is bounded
by pixels and ray-march steps, not by scene size. Existing levers such as the
light LOD (`js/preview/light-lod.js`) and pixel ratio already target that.

## Option comparison

| Concern | Current Three.js/WebGL2 | Unity WebGL/Web build | Unreal Engine |
| --- | --- | --- | --- |
| Web support | Native; this is the web | Supported desktop browsers; mobile support has changed between versions (**verify**) | The old HTML5 target was removed from the engine; no official web target (**verify**) |
| iPad Safari | Required target, observed separately from desktop emulation ([testing](../testing.md)) | Unproven here; memory limits and load size are the usual failures (**verify**) | Not a practical option |
| Payload | Small JavaScript bundle, no runtime download | Engine runtime plus data, commonly many megabytes even compressed (**verify** with an empty project) | Far larger |
| Custom ray-march shader | Direct GLSL, full control | Possible through custom shaders, but through the engine's shader pipeline and its target conversion | Possible only on desktop |
| Culling, batching, LOD | Not needed; one full-screen pass | Available, unused by this workload | Available, unused |
| Threads | Worker owns data; GL on the main thread | Browser threading support limited (**verify**) | n/a |
| Studio DOM and React widgets | Same document and the same projection | Canvas only; everything crosses a JS/WASM bridge | n/a |
| Pop-out windows | Each document makes its own canvas and engine | A second player instance per window, each with its own heap | n/a |
| Debugging | Browser tools and the existing QA scripts in `dev/` | Engine profiler and a separate build/deploy loop | n/a |
| Licensing and builds | MIT-licensed library, `npm` build | Editor licence terms, closed build toolchain, C# or IL2CPP step | Source-available licence and royalties |
| Fits the Clojure/ClojureScript contract | Yes. Model in common code, projection in re-frame | No. Scene logic would move into C# | No |

## Why "better optimized" does not follow

- **WASM is not faster than the GPU path.** The cost of this preview is
  fragment shading and ray-march steps on the GPU. Compiling the host code of
  an engine to WASM does not change shader throughput. Where WASM does help
  is CPU-heavy engine work, which this scene does not have.
- **An engine adds work.** A player has its own frame loop, input handling,
  garbage collection or allocation behavior, and often a larger fixed
  per-frame cost than a hand-tuned single pass. For a one-pass scene that is
  overhead, not savings.
- **Engine optimizations target scenes this app does not draw.** Occlusion
  culling, instancing and LOD for meshes would apply to a Room full of
  detailed models. The Room is a finite box, fixtures and shader-computed
  light. The repository's own measurement is that the expensive, repeatable
  costs are on the host: per-pixel effect evaluation, packing and merging
  ([LED LOD research](led-spatial-lod.md)). The preview does not appear in
  that analysis.
- **Fidelity needs are different from game rendering.** Fog optics are
  generated from the repository's own model (`js/preview/fog-optics.generated.js`).
  Moving that into an engine's lighting and volumetric systems would replace
  a specified, testable model with an engine's approximations.

## When an engine could make sense

These are the conditions under which the answer might change. None holds today.

- **Asset-heavy venues.** If authors need imported venue meshes with
  thousands of draw calls, baked lighting and animated props, an engine's
  scene machinery starts to pay for itself.
- **A separate native visualizer.** A desktop Unity or Unreal application
  fed by the existing state stream could serve as an optional high-fidelity
  previsualization tool, in the way lighting previs software does. This keeps
  the Studio's web preview and avoids the iPad and bundle-size problems. It
  would be a new client of the common projection, not a replacement.
- **A proven WebGL bottleneck.** If measured frame time on target hardware
  shows the shader cannot reach the budget after the cheaper options below,
  then an alternative backend is justified. Raw WebGL2 would be compared with
  WebGPU first, since WebGPU keeps the same web-native integration.
- **Mobile engine support matures.** If a Unity or similar Web build runs on
  iPad Safari within memory and load budgets, the platform objection falls
  away. The integration objection remains.

## What to do instead

In order of cost, each with an acceptance check that fits the repository's
measurement rules (record the workload and what is excluded):

1. **Profile the real preview first.** Capture GPU time and frame time for the
   shipped shader on the target iPad and a desktop browser with a large rig.
   Neither software WebGL nor a synthetic loop stands in for this. The
   [benchmark evidence](../benchmarks/README.md) holds software WebGL
   reports; they do not establish GPU cost.
2. **Tune the shader and the resolution.** Reduce ray-march steps adaptively,
   render fog at a lower resolution and upsample, and lower the pixel ratio
   under load. All are local to `js/preview/` and testable with the existing
   renderer tests in `test/js/`.
3. **Cap light work by distance and contribution.** The existing light LOD
   (`js/preview/light-lod.js`) is the place; measure before widening it.
4. **Evaluate WebGPU for the preview as a separate spike.** It keeps the
   current ownership, the DOM integration and the shared widgets. The
   [rendering architecture](../architecture/rendering.md) already notes that
   WebGPU uses WGSL, so a shared IR is needed rather than one shader.
5. **Only then** consider an engine, as the optional native previs client
   described above.

## Spike, if the triggers are met

A spike is a time-boxed experiment on a branch. It does not touch the
shipping preview and sends no output.

1. Build the smallest Unity Web project that draws a single full-screen
   quad with the room shader ported, fed by a captured `output.values`
   snapshot.
2. Measure on the target iPad and a desktop browser: download size
   (compressed and uncompressed), time to first frame, steady-state frame time
   and 99th percentile, peak memory, and behavior after context loss or tab
   suspension.
3. Measure the same scene, same resolution and same captured data with the
   current Three.js preview, in the same session.
4. Record excluded costs: the bridge for pointer and gesture events, pop-out
   windows, and the React widgets that overlay the canvas.
5. Accept an engine backend only if it beats the current preview on the
   target iPad frame-time 99th percentile by a margin that covers the bridge
   cost, fits a stated size and memory budget, and keeps the preview
   disposable (a lost context must not affect output).

## Ownership

* **Tolglow** owns the Studio scene and preview. A change here edits
  `js/preview/` and the shared projection.
* **Afterglow** owns moving-head calibration, GLSL, GPU dispatch and readback.
  Nothing in this question moves that boundary.
* Any native previs client would consume the common state stream and commands
  like every other client ([Studio state stream](../state-stream.md)).

## Status

Answered as research. No implementation follows from this issue. Follow-up
work, if wanted, is the profiling in step 1 above and, separately, a WebGPU
spike; neither is started.
