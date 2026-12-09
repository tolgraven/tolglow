# Composing effect building blocks

A cue can expose a dimmer control while the effect applies the same travelling water pattern to brightness, color and optical focus. Changing the cue’s dry level still changes the whole look. Each stage can be replaced, reordered or given its own phase and wet amount.

```clojure
(def water {:block :optics/through-water
            :inputs {:frequency 0.8 :phase {:op :bar} :rate 1.0 :depth 0.55}})

(def pool
  {:id :pool :name "Pool light" :version 1
   :params {:level {:type :number :bounds [0.0 1.0] :default 0.8}}
   :outputs {:dimmer {:op :param :key :level}
             :color [0.9 0.75 0.4]
             :focus {:op :varying :key :lens}}
   :blocks {[:params :level] {:stages [water]}
            [:outputs :color] {:stages [water {:block :optics/gel
                                               :inputs {:transmission [0.7 0.95 1.0]}}]}
            [:varyings :lens] {:base 0.66 :stages [water]}}})
```

Publish the effect through the usual definition registry. Bind its ID to a cue. The numeric fields compile once per definition and rig, and the chosen scalar, typed CPU or native shader backend evaluates them using the effect’s captured clock. Effect definitions and their local prefab data round-trip in a Transit show file.

## Signals and stages

| Stage | Effect |
| --- | --- |
| `:optics/through-water` | Two intersecting wave trains in space and musical time. Depth controls the strength of the ripple. |
| `:optics/ribbed-glass` | A periodic transmission band along one coordinate. |
| `:optics/gel` | A linear RGB transmission factor for color fields. |
| `:optics/fog-transmission` | Beer–Lambert transmittance from extinction per metre, density and distance in metres. |
| `:lfo/sine`, `:lfo/triangle`, `:lfo/saw`, `:lfo/pulse` | A normalized oscillator. A cycle lasts one beat by default. Supply a bar or phrase expression, or scale the phase, for other musical divisions. |

In Studio, open **Assign blocks → Inputs** on an oscillator stage. Choose **Cue launch** to run from the cue's elapsed beats with its captured meter, or **Show transport** to align with the current shared beat and meter. Set a period in beats, bars or phrases and an offset in cycles. These choices are independent of when cue launch is quantized.

```clojure
{:block :lfo/saw
 :inputs {:phase {:op :oscillator-phase :phase-reference :transport
                  :period {:bars 2} :phase 0.25}}}
```

Cue launch freezes on instance pause and preserves its elapsed phase through a transport seek. Show transport continues during an instance-only pause, follows transport seeks, and recomputes bar and phrase periods from the current meter. A stopped show beat freezes transport phase. Predictive keyframes sample the corresponding shared beat at each endpoint and interpolate the output between them.

Each stage specifies a `:block`, optional `:inputs`, `:mode`, `:amount` and `:coordinates`. Modes are `:multiply`, `:add` and `:replace`. For a wet amount from zero to one, multiply interpolates its factor from unity, add scales its offset and replace crossfades to the generated value. Omit the amount for the full effect. Scalar factors broadcast over numeric color and vector components. Output validation still follows the channel type and the show’s HDR settings.

A beat, bar or phrase tween can supply the dry signal, or feed a stage input. The host samples that tween once for the current effect clock and supplies its numeric result to every selected fixture. The chain result is available before the downstream envelope, native compositing, master and channel packing.

Use `[:outputs 2]` to attach a stage to the third assignment when an ordered output list writes the same channel more than once. A varying is private to an effect and needs a base expression. Its result can feed any number of outputs through `{:op :varying :key :lens}`. A cue parameter uses its effective value after upstream control mappings as the dry input. Cycles between named bindings fail during compilation.

## Planes, mesh surfaces and volumes

World coordinates are in venue metres. To project onto the floor, specify `:coordinates [{:op :position :axis :x} {:op :position :axis :z}]`. Two coordinates imply zero depth. Three expressions can rotate, stretch or animate the sampling space. On a folded LED surface, give each fixture or pixel a chart coordinate alongside its physical position, such as `{:position [3.4 1.2 -0.6] :surface-uv [0.75 0.25]}`. Select `:coordinates :surface-uv` on a water stage to follow that chart, then leave a gel stage at its default world coordinates to tint by physical height. UVs can tile beyond the unit square. Each fixture without a chart uses its world X and Y. The target-local block trace includes the resolved UV pair and the physical position of the selected fixture. A saved Transit show retains the original chart.

An effect can extend `:prefabs` with a data-only template. For example, this material makes a soft band that travels across the surface.

```clojure
{:show/band {:name "Travelling band" :mode :multiply
             :inputs {:phase {:op :bar} :frequency 2.0}
             :glsl "0.7 + 0.3 * cos(6.283185307 * (uv.x * frequency - phase))"}}
```

A prefab accepts a numeric GLSL expression or a typed IR `:expression`. Supported GLSL includes arithmetic, coordinate components, input names, scalar and vector functions, and vector constructors. Use `position.x/y/z` for stage-local coordinates, `world.x/y/z` for physical space and `uv.x/y` for the independent chart. The compiler checks types and arity and emits actual fragment or transform-feedback shader programs. Texture samplers, loops and arbitrary shader entry points require a separate rendering backend.

Use `tolglow.signals/waveform-block` to capture a registered waveform as a local prefab. Its selected version and parameter defaults travel with the effect. Pass `:phase-reference`, `:period` and `:phase` to set the prefab's phase input default. Use `{:channel :slope}`, `:angular-velocity` or `:jagginess` to drive a second field from the waveform’s motion.

## Reuse a material across the show

In **Definitions**, choose **New** on the **Materials** group, then a template, name the material and give it an ID such as `:tour/ripple` (enter `tour/ripple` in the ID field). Change the blend mode or input defaults. For a custom numeric shader, start from **Travelling ripple** and edit the GLSL expression. **Add an input** gives an expression a named number, RGB triplet, beat or bar source.

The preview samples the draft over a 4 × 2 metre XY plane at Z=0. Scrub one four-beat bar (120 BPM) and change the dry level to test its transmission, offset or replacement. The readout retains the raw range, including values above unity. **Save material** publishes it to the show library, where it becomes a row of the Materials group; that row opens it in the designer again. A stale edit reports the conflict and **Reload library** retrieves the current version. Reload library stays available while a save waits for its answer. A material another session removed stays in the designer as a new, unsaved one, and **Save material** puts it back. Deletion checks running global variable chains for references.

Store reusable definitions under `[:settings :prefabs :definitions]`. In Studio, open **Definitions → Assign blocks**, select an output, cue parameter or private input and choose the material by name. The same stage ID works in a global variable chain.

```clojure
{:prefabs
 {:definitions
  {:venue/copper-ripple
   {:name "Copper ripple" :mode :multiply
    :inputs {:phase {:op :bar} :depth 0.4}
    :glsl "mix(1.0, 0.5 + 0.5 * cos(6.2831853 * (position.x - phase)), depth)"}}}}
```

The same maps work in the application's EDN config. Enable `:prefabs` and `:variable-blocks` in the default config to register the materials before installing the variable bindings. A show file stores their effective settings alongside the published effects.

For example, place `{:block :venue/copper-ripple}` in the color stages of two independent effects. Each published revision captures the shared definitions it uses under `:imported-prefabs`. A later library edit takes effect in global variable chains on the next frame. Republish an effect to adopt the edit there. Pinned and archived revisions keep their original look across Transit saves and reloads. An effect can override a shared material by providing the same ID in its own `:prefabs` map.

## Read a live audio or sensor input

Use `{:op :variable :path [...]}` to take a numeric source from the current show frame. The path starts inside `:variables`. The same expression works as an output, a private varying's base, a stage input, a wet amount or a component of an expression. For example, let bass energy set the strength of a gel while a controller chooses its RGB transmission.

```clojure
{:outputs {:color [0.8 0.7 1.0]
           :dimmer {:op :variable :path [:audio/energy]}}
 :blocks {[:outputs :color]
          {:stages [{:block :optics/gel
                     :inputs {:transmission {:op :variable :path [:controllers "watch" :tint]
                                             :type :vec3}}
                     :amount {:op :variable :path [:audio :features :low-rms]}}]}}}
```

In **Assign blocks**, tap **Map signal** beside a stage input or its wet amount. Type a source name and choose a matching number or vector. The material designer uses the same control beside each input default. For a disconnected controller, choose **Enter a path** and enter its relative path, for example `[:controller "wrist" :tint]`. A stage reset restores the template default. In the material designer, **Use fixed value** switches back to a numeric control. The setting takes effect when you publish the effect or save the material.

The audio analyzer publishes `:low-rms` and `:audio/energy`. Provide the controller tint as a three-component vector. Paths accept keyword keys, string keys and nonnegative vector indices. A scalar defaults to `:number`. Declare `:vec2`, `:vec3` or `:vec4` on each read of a vector, or on its variable binding. All uses of one path must agree on type. A plan supports up to 64 distinct inputs.

A shared material can put this expression in its `:inputs` defaults and each stage can override it. The material designer takes one snapshot of the running show’s resolved variables for each draft preview. When a source is missing, the draft remains available to save and the preview reports which input it needs. Effects sample the resolved signal once for a frame and supply it to their numeric fields. The graph inspector uses that frame's captured inputs. Changing a consumed variable refreshes a predicted keyframe. The musical forecast stays in place when an unrelated variable changes. The unmodified source and the material definition are both available after a Transit restore.

## Shared variables

Attach a chain to `[:variables :weather :density]` in an effect and read it through `{:op :variable :path [:weather :density]}`. This resolves the input privately for that effect. To shape it for every running effect, configure the same path in show settings.

```clojure
{:variable-blocks
 {:bindings {[:variables :weather :density]
             {:stages [{:block :lfo/triangle :mode :multiply
                        :inputs {:phase {:op :oscillator-phase :phase-reference :transport
                                         :period {:bars 1}}}}]}}}}
```

Global chains sample once per show frame. They start from current source values every time, so repeatedly applying a transmission factor does not accidentally decay a stationary sensor reading. The effect frame, reactive graph and `tolglow.show/variables` expose the resolved values. The saved show retains the source values and settings needed to reproduce them. Code effects can also compile `afterglow.render.blocks/middleware` for a numeric path in their own context.

## Inspecting a chain

Open a running effect’s block inspector and select its binding and fixture. The dry value, every signed stage change and the final result use the effect's captured parameters and the phase references declared by its inputs. With no fixture chosen the preview samples the venue origin. An instance's result is absent if the selected fixture is unknown or outside its assignment. The rolling history lives in the viewing surface. Closing the inspector releases the query.

If the runtime predicts keyframes, the inspector distinguishes values sampled at an endpoint from current interpolated native output. Opening an inspector never runs the effect a second time. A failing shared variable chain holds its last successful value in the same show epoch when available. If a sensor replaces a parent map with a scalar, the show keeps that scalar and skips the affected nested binding until the path is writable again. Other bindings continue to resolve. Failure and recovery enter the runtime event stream.

Headless clients can acquire `[:runtime/block-trace instance-id binding-path target-id]`. For a global variable, pass nil as the instance ID and omit the target. `[:runtime/block-library effect-id]` lists the available stages and input defaults. The passive Push webview takes the selected trace from the display capture worker. Configure `[:settings :controllers :push-display]` with `:mode :block-trace`, `:binding-path` and optionally `:target-id`.
