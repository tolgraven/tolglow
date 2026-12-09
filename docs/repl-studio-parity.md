# Using the same show from the REPL and Studio

When a performer can do something to a show, they should be able to find and do it from both the running REPL and Studio. A cue pad and a Clojure form can feel quite different while addressing the same cue, parameter or instance. This is a standing review agreement under R94. The examples below cover part of the show. [Request register](request-coverage.md) · [GitHub Issues](https://github.com/tolgraven/tolglow/issues)

## Try the round trip with Ember

Open **Perform** in a preview show with the **Night studies** demo page. In the header, **Open Clojure REPL** opens a trusted session with this show's handle bound to `runtime`. In an editor connected over [nREPL](web-repl.md#editor-nrepl), the same handle is `user/runtime`. [Studio controls](studio-ui.md) · [REPL access and session bindings](web-repl.md)

Run the following forms individually. An accepted launch returns the ID of the running instance. The **Ember** card in Perform belongs to that instance. The unfired pad in the cue grid represents its definition.

```clojure
(require '[tolglow.show :as show])

(def launched
  @(show/submit! runtime {:op :cue/launch :cue-id :ember
                          :launch {:mode :persistent}}))

(select-keys launched [:status :instance-id])
```

On the active card, move **Level**. Read the result in the REPL, then send a value back and watch the same control update.

```clojure
(defn active-ember []
  (some #(when (= (:id %) (:instance-id launched)) %)
        (:instances (show/snapshot runtime))))

(get-in (active-ember) [:params :level])

@(show/submit! runtime {:op :param/set :instance-id (:instance-id launched)
                        :param :level :value 0.35})
```

Use **Release** on the card or submit the form below. The release envelope can keep the instance visible while it fades. To start again from Studio, select **Toggle** and tap the idle **Ember** pad. Its new running instance has a new ID. [Demo definitions](../src/tolglow/demo.clj) · [Studio command handling](../src/studio/tolglow/studio/events.cljs) · [Runtime snapshots and command submission](../src/tolglow/show.clj)

```clojure
@(show/submit! runtime {:op :instance/end :instance-id (:instance-id launched)})
```

## Migrate a running cue's state

A cue whose `:reload-policy` is `:migrate` transforms its private state when a
newer effect revision is published. Studio and the REPL publish through the
same `:definition` operation and read the same instance projection. The
running card's effect inspector header shows `v2` and an **On new revision**
selector with the instance's policy. From the
REPL, publish a revision with a portable `:state-migration`
([declaration](effect-recipes.md#migrate-running-effect-state)):

```clojure
@(show/submit! runtime {:op :cue/launch :cue-id :ember
                        :launch {:mode :persistent :reload-policy :migrate}})

(let [{:keys [registry]} (:model (show/export-show runtime))
      effect (get-in registry [:effects (get-in registry [:cues :ember :effect-id])])]
  @(show/submit! runtime :definition
     {:kind :effects
      :definition (-> effect (update :version inc)
                      (assoc :state-migration {:from {(:version effect) [{:op :default :path [:phase] :value 0}]}}))}))
```

The `:launch` option opts this one instance in; a cue's own `:reload-policy`
sets the default for its launches. The snapshot shows `:effect-version` and
`:reload-policy` for the instance. A failing migration leaves the instance on its last good
revision with a `:reload-fault` whose `:stage` is `:migrate`. Studio lists it
in that inspector's diagnostics as `migrate · v1 → v2 · <message>`, with each cause's
location, such as `{:path ["state-migration" "from" 2 0 "path"]}`.
The REPL reads the identical map from the snapshot or the durable subscription:

```clojure
(require '[afterglow.reactive :as reactive])
@(reactive/subscribe (show/reactions runtime) [:runtime/effect-faults])
```

A rejected revision does not disturb modulation. A controller owned by the cue,
or one that modulates it, keeps its seed and schedule, and a bound waveform
keeps its value. Both surfaces read the same controller projection, so its
`:ticks` and `:next-beat` continue across the rejected publication:

```clojure
(get-in (show/snapshot runtime) [:modulation :controllers])
```

A modulation period outside 1/1024 to 2^40 beats is refused when it is
published, started or bound. The REPL acknowledgement and Studio's request
error carry the same message, which names the field. A cue owner whose bar
period leaves the range only in its captured meter runs without its controller.
Both surfaces then read the same `:modulation/refused` diagnostic, which the
Studio modulation panel lists:

```clojure
(get-in (show/snapshot runtime) [:modulation :diagnostics])
```

A controller that skips a backlog beyond its catch-up budget reports
`:modulation/rebased` in the same projection.

Gap: the Studio interval field checks only that the value is positive. The
server's request error is the only range feedback Studio gives. The panel's
rendering of the refusal has not had a browser review.

Change a running instance's policy from either surface with the same
command. The Studio selector sends it; it applies to the instance's whole
native layer, and a changed policy clears the `:reload-fault` so the new policy
retries the current revision, for example `:preserve-state` after a failing
`:migrate`:

```clojure
@(show/submit! runtime :command {:op :instance/set-reload-policy
                                 :instance-id instance-id :reload-policy :preserve-state})
```

Gaps: a cue's default policy for new launches is still authored in cue EDN or
the REPL. The automated check compares the REPL
subscription with Studio's Ring `/api/state` projection
([test](../test/tolglow/effects/state_migration_test.clj)); the rendered
inspector has not had a browser review for this policy.

## Read a definition as Studio shows it

The **Definitions** editor and its Neovim buffer show a registry entry as
pretty-printed EDN. The host and Studio share one printer,
[`tolglow.studio.pretty`](../src/shared/tolglow/studio/pretty.cljc), so the REPL
prints the same text from the same data:

```clojure
(require '[tolglow.studio.pretty :as pretty])
(println (pretty/edn (get-in (:model (show/export-show runtime)) [:registry :effects :ember])))
```

A collection stays on one line when it fits 100 columns. Otherwise every map
entry gets its own line; a value that does not fit after its key starts the next
line, indented two columns past the key, so deep expressions drift right slowly
(only very deep ones, such as the showcase `:confetti` expression, still pass the
width). A vector of scalars fills its lines, except a keyword-argument vector
(`[:key value …]` with at least one value that is not a keyword), which puts each
pair on its own line; a vector of keywords only, such as a target list, fills its
lines. `:id`, `:version` and `:name` come
first; small maps keep their authored order and larger maps sort their keys. The text reads back to the same data and has no trailing newline,
so the Neovim echo of a loaded definition matches it exactly. The layout is a
view only: publication reads any EDN layout, and the registry stores data.
ClojureScript prints whole floats such as `1.0` as `1`, so text that Studio
generates (**Generate EDN**) can differ from the host's text in those numbers.
Studio's read-only data views (debug event data, sensor UDP status, fault
locations, RDM readback and job results) use the same printer, and tool-call
JSON in the Assistant is indented by two spaces. The Develop REPL console
pretty-prints a data result or error data with the same printer, inside the
REPL's existing bounds (64 items per collection, 10 levels, 8192 characters per
result). Printing stops at the character bound, and a map or set longer than
64 items shows the first 64 that `pr` would show, sorted, so a huge result costs
no more than the text shown. Strings and other values print as `pr` prints them.

## Publication checks

Studio's **Definitions** editor, agents' `publish_effect` and the REPL all
publish through `submit! :definition` (#784). In a scheduled show the
revision is validated and compiled once on the compile worker before the
frame owner commits it. A publication submitted just before an owner cycle
can therefore be acknowledged one cycle later. Messages that depend on it,
such as a cue pinning the new revision or a launch of that effect, wait with
it. Blackout, master, transport and other controller input do not. Acks,
refusals and revision numbers are the same on both surfaces and with or
without the worker. There is no new command or
projection, and no gap. [Effect fault isolation](effect-fault-isolation.md)

```clojure
@(show/submit! runtime :definition {:kind :effects :definition revision})
;; => {:status :accepted :kind :effects :id ... :version n ...}
```

Aim paths and modulation cues (`submit! :aim-path`, `:modulation-cue`) are
checked the same way (#811).

Rig edits from Studio's rig editor and the REPL (`submit! :rig`,
`:fixture-patch`) are acknowledged once the worker has compiled the new
patch and the running effects' programs for it. The frame that applies an
edit renders the new rig whole. Launches go ahead on the current rig while
the edit waits. Both surfaces read the pending edit from the snapshot as
`[:status :rig-edit-pending]`, and Studio's rig view shows it.

The HTTP reply for `/api/rig` or a fixture patch can say `pending` after 5 s.
In that case Studio keeps the rig draft unsaved and says the show is
compiling. Each save sends a `:receipt-id`; the pending reply names it, and
Studio settles when that receipt appears in the projection's
`:rig-edit-results`: "Rig saved" when accepted, the show's message when
refused. Another rig change that lands meanwhile settles nothing. The REPL
reads the same receipts from `(:rig-edit-results @(:state runtime))`.

A `:rig` edit sent before the previous one's reply is refused, because its
basis changed; wait for each reply.

```clojure
@(show/submit! runtime :rig (update-in (:rig (:model @(:state runtime))) [:fixtures 0 :position 0] + 0.01))
;; => {:status :accepted}
```

## Prepared grid launches

Studio pads and REPL commands with `:grid` use the same `cue-timing/schedule`
operation. `show/start!` prepares the targets and capability verdict while a
launch waits and checks those inputs again at the beat. Both surfaces receive
the cue's grid receipt. The runtime snapshot also reports how admission used
the preparation, including capability rejections and aim-path refusals.

```clojure
(get-in (show/snapshot runtime) [:status :prepared-launches])
;; => {:prepared 11 :installed 9 :rejected 2}
```

Studio receives these counts in the shared snapshot. Reading the counts uses
the REPL until Studio has a diagnostics view that displays them.

## Sample a gradient parameter

An effect output can read a `:gradient` parameter with
`{:op :gradient :key :palette :args [position]}` (#689). It is ordinary
definition data. The REPL builds it with `fx/gradient`, and Studio's
**Definitions** editor accepts the same EDN. Both publish through the shared
`:definition` operation. Both surfaces get the same refusal for
`{:op :param :key :palette}`, with a message that names the `:gradient` form.
[Gradient samples](effect-recipes.md#sample-a-gradient-parameter)

```clojure
(require '[tolglow.effects :as fx])
@(show/submit! runtime :definition
   {:kind :effects
    :definition (fx/effect :user/ramp
                  {:params {:palette (fx/parameter [{:position 0.0 :color [1.0 0.0 0.0]}
                                                    {:position 1.0 :color [0.0 0.0 1.0]}])}}
                  (fx/color (fx/gradient :palette (fx/position :x))))}})
```

A running instance's gradient changes through `:param/set` or a `:param/ramp`
with a vector of stops. The running card's parameter row draws the committed
stops as one ramp, and the rig output shows the sampled colours on the next
frame. A value with more stops than the schema's `:max-stops` is resampled for
output. Both surfaces read the reduction from the same instance projection: the
REPL reads it as below, and the card's row says "Outputs sample 8 evenly spaced
stops of 10".

```clojure
(:gradient-reductions (first (:instances (show/snapshot runtime))))
;; => {:palette {:from 10 :to 8}}
```

Gap: Studio and Push have no stop editor. Studio displays a gradient value but
cannot change its stops, so stops are edited in the REPL, in definition EDN or
through the scheduler. The Push multi-pad stop editor is tracked in
[issue #529](https://github.com/tolgraven/tolglow/issues/529).

### Sample a gradient in a block input

A block stage input of colour type can hold the same sample (#775), for
example a colour gel whose transmission follows the gradient along x. The common
data is the stage input in the definition's `:blocks` map:

```clojure
{:blocks {[:outputs :color]
          {:stages [{:block :optics/gel
                     :inputs {:transmission (fx/gradient :palette (fx/position :x) {:extend :mirror})}}]}}}
```

In Studio, **Library → Assign blocks** offers **Gradient sample** for a colour
input when the definition has a gradient parameter. It picks the gradient,
draws its stops with the parameter row's ramp, picks the extension and edits
the position as a scalar input of its own: a constant, a fixture position axis,
a scalar parameter, a clock, a musical-period oscillator or a scalar private
varying whose stages run an oscillator block. **Write stages to EDN** writes the
form above, and loading a definition that contains it shows the same choices.
A parameter or varying input lists what the compiler accepts there: a scalar
input reads numbers, and a colour input reads colours and numbers (the IR
broadcasts a number). A private varying takes its base's type, parameter reads
included, so only a scalar varying is offered as a gradient position. A gradient
is never offered as a plain `{:op :param}` input, and **Block binding** no
longer lists a gradient. Publishing goes through the same `:definition`
operation as the REPL, with the same refusals and messages.

From the REPL, read what Studio published and the colours it renders:

```clojure
(get-in (some #(when (= :tide-gel (:id %)) %) (:effects (show/snapshot runtime)))
        [:blocks [:outputs :color] :stages 0 :inputs :transmission])
;; => {:op :gradient, :key :palette, :args [{:op :position, :axis :x}], :extend :mirror}

(update-vals (get-in (show/snapshot runtime) [:output :values]) :emitted-color)
```

A REPL publication of the same definition shows in Studio's Definitions list.
Loading it into the EDN editor and opening **Assign blocks** shows the sample
for editing. After `npm run studio:build`,
`CHROMIUM_PATH=… lein with-profile +dev run -m tolglow.qa.block-builder-gradient target/block-builder-gradient-qa`
authors, publishes, reloads and revises the sample in headless Chromium, and
reads each published definition and the rendered pixel colours from the show
in between. Gap: Studio cannot edit the stops themselves, as above.

## View recent cues

In **Perform**, the **Recent cues** tab puts the latest successful launch in
the top-left pad. The page holds up to 64 distinct cues and updates when a cue
launches. Launch a cue from the REPL with the same command shown above and
compare the tab with the committed page in the snapshot.

```clojure
(:recent-page (show/snapshot runtime))
```

## Match strip pixels to a fixture

Publish a fixture type with `:bounds-m` using **Fixture Library → Advanced definition · EDN**. Its patched extent appears in the rig snapshot in both Studio and the REPL. The REPL's `strip-segment-selector` produces the fixture IDs that either client can submit with a cue launch. Studio's picker still requires a resolved selection. [Strip extent example](spatial-show.md#match-a-strip-to-a-fixtures-extent)

## Select and reorder running cues

In **Perform → In the mix**, open **Detail** on a running card to select that
launch for editing. If the same cue is running more than once, the cards
show their distinct launch IDs. **Reorder** opens a separate mode. Choose
**Move** on one running card and **Place after** on another. The cards show
the committed compositing order.

From the REPL, read the first two running launches in the current order and
submit the same operation. Watch **In the mix** update in Studio.

```clojure
(let [{:keys [active-instance-order instances revision epoch runtime-id]} (show/snapshot runtime)
      running-ids (into #{} (map :id) (filter #(= :running (:phase %)) instances))
      [first-launch second-launch] (filter running-ids active-instance-order)]
  (when second-launch
    @(show/submit! runtime {:op :instance/move-after :instance-id first-launch
                            :after-instance-id second-launch :expected-revision revision
                            :epoch epoch :runtime-id runtime-id})))
```

### Select and reorder from a Push 3 pad grid

A Push 3 in User Mode can open the same two modes on its pads
([issue #545](https://github.com/tolgraven/tolglow/issues/545)). Bind captured,
otherwise unbound buttons under `:cue-grid` when connecting. The grid shows
one pad per running launch in the committed order, top-left first, in the
launch's pad colour. Select commits that surface's selection,
`:control-surface/layout {:selected [:instance id]}`, and never launches or
ends anything. There is one selection: the Push encoders and display always
edit the committed launch. When the Push moves its own target, for example
by launching from a pad with the grid closed, that launch becomes the
committed selection. Stopping a cue from a pad leaves the selection where it
was. Pressing the selected pad in Select points the encoders
back at it. A selected launch that ends reads as no selection, and a restore
moves the selection to the restored launch. Reorder
takes a first pad, which blinks, and a second pad as the target. It sends
the same `:instance/move-after` with `:expected-revision` as **Place after**.
A press on a pad whose launch moved since the last refresh does nothing.
Page Up and Page Down move the surface window, so 70 launches take two pages.
Code lives in `tolglow.surface.cue-grid`, which holds the modes and the
`:active-cues` content, and `tolglow.surface.push-3`, which holds the pad and
button addresses and the LED bytes.

```clojure
(show/connect-device! runtime :push-3
  {:session-id "push-a" :user-mode? true :expression-mode :poly-aftertouch
   :input-index 0 :output-index 0 :layout captured-layout
   :cue-grid {:buttons {:select :cue-grid/select :reorder :cue-grid/reorder
                        :up :cue-grid/page-up :down :cue-grid/page-down}}})
(let [grid (some #(when (= "push-a" (:id %)) %) (:logical (:control-surfaces (show/snapshot runtime))))]
  [(:window grid) (:count grid) (get-in grid [:layout :selected])])
;; => [{:x 0, :y 0} 70 [:instance "0:12"]]
@(show/surface-layout! runtime "push-a" {:selected [:instance "0:14"]})   ; the Push encoders follow
@(show/bank-surface! runtime "push-a" :down)                               ; launches 65–70
```

In Studio, **Perform → Group mixer → Surfaces** shows the grid's session box as
"Cues 65–70 of 70", with page buttons and the selected launch. Each **In the
mix** card on the current page has a row·pad badge such as `push-a 1·3`. The
selected launch shows **Selected on push-a**. With **Follow selection** on,
**Detail** on a card pages the grid to that launch and selects it there. Two
Pushes linked with `{:mode :extend :direction :down}` page as one 128-pad grid.
`lein with-profile +dev run -m tolglow.qa.push-cue-grid-browser` checks this
round trip with a virtual Push 3 in headless Chrome.

**Tracked gaps.** The pad LED bytes use the Push 2 palette and animation
channels. Push 3 pad addresses come from a capture. Neither has been checked
on a physical Push 3 yet; the #545 hardware checklist is still open. Studio
selection opens **Detail** but the Push selection only adds a badge in Studio.
Because the selection is shared, **Follow selection** in Studio also moves the
Push encoders to the card a Studio user opens, even while someone else is
playing the Push. A Push launch likewise changes the selection Studio shows.
There is no per-operator selection yet. `:cue-variation-pads?` is refused
together with `:cue-grid` on Push 3, because both own the pads.
Pushes extended to the right need `:columns 16`. A Studio grid cannot mirror
the Push yet (#706 slice 5), and the Push has no shuffle button.

### Select and reorder from a Push 2 pad grid

Push 2 runs the same grid (`tolglow.surface.push-2`, #706): the same
content, commands, paging and shared selection, attached as an
`:ableton/push-2-grid` surface. `:active-cue-grid? true` now selects it with
Afterglow's buttons (Select CC 48, Duplicate CC 88 for Reorder, Page Left and
Right CC 62/63 to page while the grid is open; closed, they keep paging the
encoders' launch), and `:cue-grid {:buttons {cc action}}` picks other button
CCs. Afterglow's own Push 2 active cue grid is no longer used. The pads go
through the Push 2 profile's acknowledged palette LEDs, so a press acts only
on the mapping the Push acknowledged. There is no pad animation on Push 2: the
selected launch is full brightness, the others dimmed, and a launch chosen for
Reorder is white; Duplicate is half lit until a launch is chosen. A Push 2 and a Push 3 grid link like any two cue grids. The
cue variation overlay (Note) still works beside it; Select and Duplicate do
nothing while that overlay is open.

```clojure
(show/connect-device! runtime :push-2
  {:session-id "push2" :input-index 1 :output-index 1 :active-cue-grid? true})
@(show/link-surfaces! runtime "pads" ["push-a" "push2"] {:mode :extend :direction :down})
```

**Release note: `:active-cue-grid? true` on Push 2 changed meaning.** It used
to open Afterglow's own Push 2 grid, which kept its page and choice on the
device. It now runs the Tolglow grid:
- The Push 2 attaches an `:ableton/push-2-grid` control surface under its
  session ID. That surface, its window and its selection persist with the
  saved show, like any surface.
- On connect, the launch the Push encoders edit (the latest, without a press)
  is published as the surface's shared selection, which Studio shows.
- Select commits the shared selection (`:control-surface/layout`) instead of
  only changing the encoders' target, so Studio, the REPL and linked surfaces
  follow it.
- Page Left/Right move the committed surface window (`:control-surface/bank`)
  instead of a private page.
- The device display shows `:pad-overlay {:layout :cue-grid}` instead of
  Afterglow's `:active-cue-grid` view.
- Duplicate is still half lit (CC value 64) in Reorder until a launch is
  chosen, as in Afterglow's grid (`push-2/default-leds` `:button-half`).
Afterglow's grid itself is unchanged; Tolglow no longer enables it.

`tolglow.surface.push-2-cue-grid-test` replays recorded Push 2 MIDI (palette
replies, LED acknowledgements, buttons, pads) through `show/connect-device!`
and reads the pad colours back from the palette writes. **Gap:** Push 2 is not
on this Mac, so none of this is verified on hardware (#218).

### Set a running layer's priority

In **Reorder**, choose **Move** on a running card, enter a **Layer priority**
and select **Set priority**. Lower priorities compose first. If the selected
layer joins an existing priority, it composes after the peers already there.
An active native layer moves all of its current members together. Each launch
keeps its ID, parameters and timing. The cards display committed priorities and
order, including edits made through the REPL or OSC.

```clojure
(let [{:keys [revision epoch runtime-id]} (show/snapshot runtime)]
  @(show/submit! runtime {:op :instance/set-priority :instance-id (:instance-id launched)
                          :priority 4.5 :expected-revision revision
                          :epoch epoch :runtime-id runtime-id}))

;; Choose the initial priority at launch from a calculated or supplied value.
(let [priority 4.5]
  @(show/submit! runtime {:op :cue/launch :cue-id :ember
                          :launch {:mode :persistent :priority priority}}))
```

An OSC session can map a numeric input to a known active launch and another
input to the initial priority of a new launch. Each path takes one finite numeric
argument. Create the session with `show/connect-device!` and include these
entries in its `:mappings`. The live path addresses the specific launch selected
when configuring it.

```clojure
{"/ember/priority" {:op :instance/set-priority :instance-id (:instance-id launched)}
 "/ember/launch" {:op :cue/launch :cue-id :ember :priority-arg? true}}
```

### Modulate a running layer's priority

Layer priority is a typed waveform destination, `:layer/priority`: an integer
tier from −1000 to 1000 in the `:priority` category. In **Perform → In the mix**,
open a card's **Detail** and select **Source** on its **Layer priority** row, or
open the **Source** editor of an LFO already on that launch and choose
**Layer priority** under **Destination**. Set the **From** and **To** tiers. The
**Hysteresis band (tiers)**, **Minimum dwell** and **Dwell unit** (beats, bars
or phrases) fields control how far past a tier boundary the waveform must go,
and how long a tier is kept, before the layer changes order. A dwell authored in
bars or phrases at the REPL keeps that unit in the editor. **Use base value**
holds the committed priority and **Detach LFO** removes the source.

The **In the mix** cards appear in the order the latest frame composed them,
from `:effective-instance-order`. A card whose waveform tier differs from its
committed priority shows both, for example **Priority 1 · set 0**, in its header
and on the **Layer priority** row. **Reorder** captures and **Place after**
targets still use the committed order (`:active-instance-order`), because those
commands change committed state.

A manual priority change takes precedence over the waveform. **Set priority**,
**Place after**, `:instance/set-priority` and `:instance/move-after` on a launch
with a bound layer priority waveform also hold that source, recorded with
`:reason :manual-priority`. The row shows **Held after a manual priority
change**, and the projected source has `:held? true :hold-reason
:manual-priority`. **Resume LFO** or `:modulation-resume` with
`:params [:layer/priority]` returns the layer to the waveform. This matches how a
parameter edit holds a waveform on that parameter.

The REPL uses the same validated `:modulation-bind`, `:modulation-hold`,
`:modulation-resume` and `:modulation-unbind` operations. Each frame the show
owner samples the waveform once, applies the hysteresis and orders that frame
by the resulting tier. Ties keep launch order. The committed priority and
`:active-instance-order` do not change. The snapshot's
`:effective-instance-order` lists the order used for the latest frame, and the
launch's `[:parameter-sources :layer/priority]` reports the committed priority
as `:base-value` and the frame tier as `:effective-value`.

```clojure
(show/submit! runtime :modulation-bind
  {:instance-id (:instance-id launched) :param :layer/priority
   :binding {:type :lfo :waveform :triangle :period {:beats 4}
             :phase-reference :transport :from -1 :to 1
             :hysteresis {:band 1/4 :dwell {:beats 1/2}}}})

(let [{:keys [effective-instance-order instances]} (show/snapshot runtime)]
  [effective-instance-order
   (some #(when (= (:instance-id launched) (:id %))
            (get-in % [:parameter-sources :layer/priority :effective-value]))
         instances)])
```

Studio's destination list and binding fields come from the snapshot's
`:layer-priority-destination`, so the REPL and Studio share one schema. Members
of a compound native layer share one priority. A priority waveform on a member
is rejected; use **Set priority** or `:instance/set-priority` for the whole
layer. The remaining gap is a Push or OSC control surface for the hysteresis
fields; both can still bind the waveform through the shared command.

### Pick a running waveform's period

In **Perform → Live → Source**, open **Beats × Cycles**. The **4** beat column
and **3** cycle row enter `4/3` beats per cycle. **Attach LFO** or **Update
LFO** sends the exact period through the typed `/api/modulation/bind` route.
The REPL can submit the same binding with the current instance ID:

```clojure
(show/submit! runtime :modulation-bind
  {:instance-id instance-id :param :level
   :binding {:type :lfo :waveform :sine :period {:beats 4/3} :from 0.0 :to 1.0}})
```

`show/snapshot` reports the committed `:binding :period` in the instance's
`:parameter-sources`. Studio reads the same fraction when the editor opens.
To check the round trip, submit `4/3` from Studio and read it in the REPL,
then bind `1/3` from the REPL and reopen **Source**. [Issue #473](https://github.com/tolgraven/tolglow/issues/473)

### Move a running waveform to another input or activation

In an LFO's **Source** editor, **Destination** lists the free parameters of
the same launch, then those of every other running launch, grouped by launch.
**Move LFO** sends the shared `:modulation-bind` with `:from-param`,
`:from-instance-id` when the source is on another launch, and the projected
source `:identity` as `:expected-source`. The REPL submits the same operation
([example](modulation.md#waveforms-on-a-running-instance)). A cue-launch
waveform keeps its phase on the other launch; holds stay on their parameters.

A refused move reports why on both surfaces. The acknowledgement carries the
message and `[:details :reason]`, and requests with a `:request-id` also land in
the snapshot's `:parameter-source-outcomes` with `:status :rejected`, `:reason`
and `:message`. Studio reads that projection: it shows **Moving the LFO to …
was refused** with the reason, and returns the **Destination** select to the
parameter the waveform is actually on. A move chosen before the show restarted
is refused in Studio before it is sent (`:stale-show-session`). To check a
refusal, keep the editor open on a destination, replace the waveform from the
REPL with a plain `:modulation-bind`, then select **Move LFO**. [Issue #468](https://github.com/tolgraven/tolglow/issues/468)

## Solo or mute running effects

In **Perform → In the mix**, use **Solo** or **Mute** on a running card.
**Muted** and **Excluded by Solo** show why the owner has gated a card's
contribution. The action buttons show which controls are selected. A mixed
button means some of the selected category or layer members have that flag.

Use **Add once** before an action or hold Shift while clicking to use additive
mode for that action. Use **Exclusive once** or hold Alt/Option to make that
action replace the selection, even while the default is additive. The
**Defaults** control sets the normal mode for Solo and Mute independently.
Choose a category or **All running** to act on that group. Expand **Layers**
when a native composition is playing to act on a particular layer.

Read the committed selection in the REPL, then submit a change and watch the
open cards update. The same selector supports categories and native layer IDs.

```clojure
(let [{:keys [effect-selection]} (show/snapshot runtime)]
  (when-let [instance-id (first (:included-instance-ids effect-selection))]
    @(show/submit! runtime {:op :effect-selection/toggle :control :mute
                            :selector {:instance-ids [instance-id]}
                            :additive? true})))
```

To solo one running effect exclusively while the Solo default is additive,
send `:mode :exclusive`. The acknowledgement's `:selected-instance-ids` holds
only that instance, and the open Studio cards show every other card as
**Excluded by Solo** after the same commit. Clicking **Exclusive once** and then
**Solo** in Studio sends the same command; read it back with the snapshot above.

```clojure
(let [{:keys [effect-selection]} (show/snapshot runtime)]
  (when-let [instance-id (first (:included-instance-ids effect-selection))]
    (select-keys @(show/submit! runtime {:op :effect-selection/toggle :control :solo
                                         :selector {:instance-ids [instance-id]}
                                         :mode :exclusive})
                 [:status :mode :selected-instance-ids])))
```

See [Effect Solo and Mute](effect-selection.md) for the shared policy and
examples for configuring the default modes.

The X-Touch's CONTROL inverts the configured mode for one press, as the
operator's Live script does. It sends the same single toggle with the inverted
`:mode` ([X-Touch](xtouch.md#mixer-layout-tolglow-706-slice-2)), so Studio,
the REPL and the unit share one atomic command (#749).

After `npm run studio:build`, `lein with-profile +dev run -m
tolglow.qa.effect-selection-browser 18890 target/effect-selection-qa` checks both directions against the production
Studio build in headless Chrome: Studio shows a REPL exclusive Solo, and
`show/snapshot` shows the result of **Exclusive once**, Alt-click and a plain
click. Remaining gap: these gestures have not been tried on an iPad or other
real touchscreen.

## Suspend automatic section patterns

When the show starts with an enabled section pattern policy, open **Perform**
and find the **Section patterns** row under **Autonomy**, below the board. On a
narrow screen, first select **Live**. **Suspend** and **Resume** send the shared show settings
operation. **Override active** means the show has committed the suspension.
**Override off** allows automatic patterns when the policy's timing and input
conditions are met.

After clicking **Suspend**, read the committed setting in the running REPL.
Clear it there and verify that the open Studio view returns to **Override off**.
Use `true` in the same command to suspend patterns from the REPL.

```clojure
(require '[tolglow.show :as show])

(get-in (show/snapshot runtime) [:settings :section-patterns :override?] false)

@(show/submit! runtime :settings
               {:scope :section-patterns :values {:override? false}})
```

## Choose the track feel

In **Perform**, open the **Track feel** row under **Mix**. On a narrow screen,
first select **Live**. Pick a personality by its icon, mix a second one in with
**Blend with** and **Share**, draw new shapes with **Reshuffle shapes**, or
return to the authored looks with **Clear feel**. The closed row always shows
the committed selection.

Read that selection in the running REPL, then change it there and watch the
open panel follow. Both sides submit the `:personality` operation to the show
owner. IDs are the library's keyword or text IDs, weights are relative shares
and the seed is an integer.

```clojure
(require '[tolglow.show :as show])

(get-in (show/snapshot runtime) [:personalities :active])

@(show/submit! runtime :personality {:op :select :id :zigzag-shaky :seed 5})
@(show/submit! runtime :personality
               {:op :blend :mix [{:id :zigzag-shaky :weight 0.65} {:id :still-water :weight 0.35}]})
@(show/submit! runtime :personality {:op :select :id :no-such-feel})
```

The last form is refused with `"Unknown personality"` and `{:id :no-such-feel}`.
Studio shows the same message under the panel when its own request is refused,
and the committed selection stays on both sides. Studio's **Reshuffle shapes**
chooses a random seed, while the REPL names one. Studio blends the heaviest
current part with one other personality; the REPL can mix up to four.

Reviewed at `0ecbe763` and rechecked at `23485c2c` (same Studio sources, master
merged) with the optimized build in headless Chrome 155 through
the application's own REPL session: a Studio selection was read from the REPL,
a REPL selection updated the open panel, and the refusal matched on both
sides. [Operator guide](personalities.md) ·
[Browser check](../dev/studio/personality-picker-qa.mjs)

Gaps, tracked in [issue #647](https://github.com/tolgraven/tolglow/issues/647):
Studio cannot author or remove a personality or import a sharing package, and
its sculpt tool does not offer the personality input on a volume cue. Use the
`:put`, `:remove` and `:import` operations and the `:spatial-cue` spawn request
from the REPL. Close them when an operator can do each from Studio and read
the same committed library and cue definition in the REPL.

## Select a saved track profile

In **Connections → Track reference**, choose a show-host registered version
under **Saved track profile** and press **Apply profile**. The app shows the
selection from the same status read by the REPL. A changed selection waits for
fresh trusted observations before using the profile for forecasts.

```clojure
(require '[tolglow.show :as show])

(show/section-reference-status runtime)
(let [{:keys [runtime-id epoch]} (show/section-reference-status runtime)]
  (show/select-section-profile! runtime {:runtime-id runtime-id :expected-epoch epoch
                                         :profile-id "known-track-v2"}))
```

Pass `:profile-id nil` to clear the reference. Call `show/section-reference-callbacks`
to obtain the new observer callbacks after selecting a profile.
[Register saved profiles](audio-analysis.md#align-the-profile-with-a-running-show)

## Reconnect a local track reference

Supply the local mpv socket and track catalog in the host's `:section-reference`
configuration. The catalog uses canonical absolute track paths and the
configured profile's identity and duration.

```clojure
;; Add this to the show options alongside the enabled :section-patterns policy.
{:section-reference {:profile profile
                     :provenance {:source-id :mpv :session-id (random-uuid) :clock-id :show-monotonic}
                     :mpv {:socket-path "/home/operator/.local/run/mpv.sock"
                           :catalog {track (select-keys profile [:reference :duration-ms])}}}}
```

After player reconnect, show restart or restore, open **Connections → Track
reference** and choose **Reconnect mpv**. The status distinguishes unavailable,
acquiring, aligned, ambiguous and stale. A fresh session waits for matching
observations from the configured player. **Patterns suspended** reports the current manual
override, which reconnect preserves.

```clojure
(require '[tolglow.show :as show])

(show/section-reference-status runtime)
(let [{:keys [runtime-id epoch]} (show/section-reference-status runtime)]
  (show/reconnect-section-reference! runtime {:runtime-id runtime-id :expected-epoch epoch}))
```

The REPL and Studio receive the fresh reference session ID or a refusal from
the same show operation. For manually owned mpv connections, use the existing
[REPL adapter flow](../src/tolglow/integrations/README.md#observe-a-known-local-recording-in-mpv).
## Add a cue to a saved macro

In **Perform**, open a cue cell’s actions and choose **Add to macro**. Select a saved macro and press **Add cue**. Studio confirms the accepted save and the new slot appears in **Compose**. If the reply is lost, **Retry append** resends the same operation. If the cell changed before the save reached the show owner, reopen actions on the cue you want.

From the running REPL, use the IDs from `show/snapshot`, preserving keyword and string IDs as shown. Replace `:opening-look` with the ID of your saved macro.

```clojure
(require '[tolglow.show :as show])

(def append-request
  (let [{:keys [runtime-id epoch revision]} (show/snapshot runtime)]
    {:runtime-id runtime-id :expected-epoch epoch :base-revision revision
     :macro-id :opening-look :cue-id :ember :command-id (str (random-uuid))}))

@(show/submit! runtime :composition-append append-request)
(some #(when (= (:macro-id append-request) (:id %)) %) (:compositions (show/snapshot runtime)))
```

To retry an uncertain reply, resubmit `append-request` unchanged. If it has expired, inspect the committed slots before starting another append. The shared operation saves cue membership and leaves running instances in place.

## Edit a running sequence's steps

The REPL and `POST /api/composition/step` send the same `:composition-step` command. It mutes a step, adds an empty step, copies a step (after another or after itself), sets a duration or a cue step's parameter, or deletes a step, by step ID, on the saved sequence and on its running run without a restart ([#554](https://github.com/tolgraven/tolglow/issues/554)). In **Compose**, each sequence step has a mute button and **Add empty step** adds a silent step, and **⧉** duplicates a step in the draft. While the opened sequence plays, a mute on a saved step reaches playback at once; other draft edits wait for **Save & play**. On Push 3, `:step-editor` shows the steps on the pads; hold Mute and tap a step to mute it, or hold Copy to duplicate or paste steps, through the same command ([details](native-composition.md#mute-steps-from-push-3)). The examples and timing rules are in [native-composition.md](native-composition.md#edit-a-running-sequence).

```clojure
@(show/submit! runtime :composition-step {:id :chase :op :set-muted :step-id :wash :muted? true})
@(show/submit! runtime :composition-step {:id :chase :op :copy :step-id :wash :after-id :strobe})
@(show/submit! runtime :composition-step {:id :chase :op :set-param :step-id :wash :param :level :value 0.25})
;; => {:status :accepted :id :chase :step-id "step-4" :saved? true :live? true}
```

## Capture the running cues as a macro

`:composition-capture` saves the running cues as a macro, one slot per running cue instance, in render order, with each instance's current parameter values; launch mode, targets, transforms and opacity are not captured ([#546](https://github.com/tolgraven/tolglow/issues/546)). Nothing running changes. Launching the macro later starts those cues again with the captured values, persistently. `:instance-ids` narrows the capture, and an existing ID is kept unless `:replace? true`.

```clojure
@(show/submit! runtime :composition-capture {:id :opening-look :name "Opening look"})
;; => {:status :accepted :id :opening-look :slot-count 3 :skipped []}
```

In **Compose**, **Capture running** asks for a name and sends the same command to `POST /api/composition/capture`.

A Push 3 `:macro-editor` drafts a macro on the pads and saves it through `:composition-draft`, which takes `{:slots [{:cue-id :params}]}` and stores it under the next free `:push-macro-N`. Cues deleted since drafting are dropped and listed in `:skipped`. The REPL can submit the same command. See [Draft a macro on Push 3](native-composition.md#draft-a-macro-on-push-3).

```clojure
@(show/submit! runtime :composition-draft {:slots [{:cue-id :wash} {:cue-id :strobe :params {:rate 4}}]})
;; => {:status :accepted :id :push-macro-1 :slot-count 2 :skipped []}
```

## Size a macro's cards

A running macro shows its member cards together on the Live board. **Arrange** on its heading shows **S**, **M** and **L** and **‹**/**›** on each card ([#795](https://github.com/tolgraven/tolglow/issues/795)). Studio sends `:composition-cards` with a `:resize` or `:move`, which the show applies to the arrangement it holds when the command arrives. The REPL submits the same command, or replaces the whole arrangement with `:cards`. `nil` returns every card to the default small size in slot order. Other running cards keep their standard sizes, and the macro still launches its slots in slot order.

```clojure
@(show/submit! runtime :composition-cards {:id :opening-look :resize {:slot-id "slot-1" :size :large}})
@(show/submit! runtime :composition-cards {:id :opening-look :move {:slot-id "slot-1" :offset -1}})
@(show/submit! runtime :composition-cards {:id :opening-look
                                           :cards [{:slot-id "slot-1" :size :large} {:slot-id "slot-0" :size :medium}]})

(:cards (some #(when (= :opening-look (:id %)) %) (:compositions (show/snapshot runtime))))

;; The controls a member's small card shows, in pin order (#795).
@(show/submit! runtime :composition-cards {:id :opening-look :pin {:slot-id "slot-1" :parameter :level}})
@(show/submit! runtime :composition-cards {:id :opening-look :pin {:slot-id "slot-1" :parameter :level :pinned? false}})
@(show/submit! runtime :composition-cards {:id :opening-look :pins {:slot-id "slot-1" :pins [:period :level]}})
@(show/submit! runtime :composition-cards {:id :opening-look :pins {:slot-id "slot-1" :pins nil}})
```

**Pins.** In Arrange, Studio's **Small card shows** buttons send `:pin` (append one parameter after the member's pins, or remove it with `:pinned? false`), applied to the pins the show holds when the command arrives. The REPL sends the same `:pin`, replaces a member's pins with `:pins`, or includes `:pins` in a card of a whole `:cards` arrangement. A pin names a parameter of the member's effect, as a keyword or its wire string; a grouped X/Y/Z is pinned by any of its axes. A pin naming another parameter, a repeated pin or a malformed change is refused with a path. Only the pins a command introduces are checked: a pin whose parameter the effect has since dropped is pruned from the other cards by any resize, move or pin, so it never blocks an Arrange edit. A `:composition` save, from the REPL, **Compose** or a show load, keeps a member's pins by the same rule as its card, and drops a pin whose parameter its effect no longer declares instead of refusing the save. The open board shows a REPL change at once.

An unknown slot, a size other than `:small`, `:medium` or `:large`, a repeated slot or `:cards` on a sequence (even `nil`) is refused with a path, and the saved arrangement stays as it was. A REPL change reaches the open board through the show projection. A `:composition` save that omits `:cards`, from the REPL or from **Compose**, keeps the saved cards whose slot still has the same ID and cue; an explicit `:cards nil` clears them. Slots without an ID are numbered by position (`"slot-0"`, …), so give macro slots explicit IDs if you reorder them in source. Keys the snapshot adds for views (`:running?`, `:playback`, `:layer-id`, `:member-slots`) are dropped when a definition read from it is saved again. The arrangement is saved with the show.

## Audition a scene in the Room

Stage several cue and effect changes as one Room draft, watch them in the
Room, then apply them as one show transaction or discard them. Live output
keeps sending the committed show while the draft is staged. Stage, apply and
discard are ordinary owner commands, so the REPL, Studio and any adapter
receive the same acknowledgements and refusals.
[Draft model and transaction](../src/tolglow/show/scene_draft.clj) · [Issue #531](https://github.com/tolgraven/tolglow/issues/531)

```clojure
(require '[tolglow.show :as show])

;; Each stage captures the current show; a revision keeps the draft ID.
@(show/submit! runtime {:op :scene-draft/stage :draft-id "chorus"
                        :operations [{:op :cue/launch :cue-id :indigo}
                                     {:op :effect/launch :effect-id :sweep}]})

(show/scene-draft runtime)   ; draft, status, rendered/skipped frames, scheduled apply, last outcome

;; Apply now, or on the next bar of the show transport. One command ID,
;; one revision and one history entry cover every staged operation.
@(show/submit! runtime {:op :scene-draft/apply :draft-id "chorus"
                        :expected-draft-revision 0 :grid {:bars 1}})

@(show/submit! runtime {:op :scene-draft/discard :draft-id "chorus"})
```

In Studio, a staged draft shows **Draft audition** above **The Room** with its
ID, revision and number of staged operations. Only the Room renders the
draft's private frames, published in the snapshot as `:draft-output` with the
draft ID and revision. `:output` and every other preview stay live. **Apply**, **Apply on next bar** and **Discard** send the same commands
with the displayed revision. A stale revision, changed rig or registry, or a
retired instance is refused and reported in both places. The banner names a
stale draft's changed dependency and keeps a missed scheduled apply with its
reason, which `show/scene-draft` returns as `:stale` and `:last-outcome`.

The audition renders through the live frame function with its own clock,
instance state, keyframes, modulation and response history, on the CPU with
its own compiler and caches. It never sends packets, plans fog, polls display
leases, raises events or invokes callbacks. Input stages that belong to the
live show (sensors, subscribers, automatic policy, audio returns and patch
routing) do not run in the audition. Each frame is queued on an audition
worker after the live frame is published and its owner time measured, so it
never holds the owner lock or delays a live slot. A frame is skipped and
counted while the previous one is still rendering or when the live frame used
more than half its period. The Room can therefore lag the live frame by a
frame or more.

A quantized apply fires where grid cue launches fire, after the cycle's queued
input, so an earlier Discard or instance end is applied first. A clock source
or epoch change, or a backward jump of more than 1/4 beat, reports the apply as
missed. A same-source phase nudge keeps it on its boundary. The audition itself
follows the jump: its private musical anchors take the same rebase as the live
show's. While an apply is scheduled, Discard is the only way to cancel it.

The draft is a snapshot of the show at staging. Only the transport, master,
blackout and the active track feel follow the live show afterwards, since a
draft cannot stage a feel and an apply runs under the live one. The audition
never changes the feel. A later live launch, parameter edit
or settings change is not in the Room until you stage again. If the rig, any
cue or effect definition, or the material library changes after staging, the
draft shows `:stale` with the code an apply would be refused with
(`:stale-patch`, `:stale-registry`, `:stale-prefabs`) and stops rendering.
Stage it again to audition the changed show. A restart or a restore drops the
draft and its scheduled apply.

The audition has no beat-clock schedule of its own. A running master ramp on
the live show reaches the Room as its current frame value, so the Room fades
with the live show and lands on the committed level without a step. Parameter,
opacity and variable ramps edit state the snapshot does not follow: the Room
keeps the committed value from staging, also while such a ramp runs. Scheduled
events and subscriber steps fire only on the live show. The audition never
advances, commits, holds or cancels a ramp, and `show/schedule` reads the same
with or without a draft.

A retried apply returns its first receipt. An apply that reuses the command ID
of anything else is refused with `:command-id-conflict`.

To repeat the browser check on a preview-only show, build Studio with
`npm run studio:build`, then run `lein run -m tolglow.qa.scene-audition
target/scene-audition`. It stages a draft through `/api/command`, compares the
Room canvas with the live values in `/api/state`, applies on the next bar from
the banner, then makes a second draft stale with a live cue edit and discards
it. Set `CHROMIUM_PATH`, and `CHROMIUM_ARGS` to choose the GPU backend.

Open gaps, owned by [issue #531](https://github.com/tolgraven/tolglow/issues/531):

- Studio cannot compose a draft yet. Stage it from the REPL or another adapter;
  Studio shows, applies and discards it. Acceptance: compose and revise a draft
  from the cue grid, then inspect the same revision with `show/scene-draft`.
- A staged operation must name a cue by the ID type the registry holds. A live
  `:cue/launch` also finds a text-ID cue addressed by keyword, as JSON adapters
  send it; inside a draft that launch is refused with `:unknown-cue`.
  Acceptance: the same launch stages and applies from `/api/command`.
- The Push simulator and rig views still show the live frame. Acceptance: the
  Push Room shows the draft frames and a draft indicator.
- There is no structural undo for launches and definitions anywhere in the
  show. An applied draft is one history entry, so such an undo can treat it as
  one unit. Acceptance: one undo restores the show as it was before applying.
- Room screenshots on hardware and a captured boundary change remain to be
  recorded.

## Set the Room's full lights

The Room settings have a full-lights choice beside the quality tier: **Auto
full lights** (the tier's default, 4 on Low, 8 on Mobile and Desktop, 16 on
High) or 4, 8, 12 or 16 **full lights**. That many prominence-ranked lights get a real spotlight and a raymarched
fog beam, and the rest are faked beams with painted footprints (#782). When
more heads are lit than the budget, the Room's status line reads, for example,
`20 lit · 12 full lights`.

While quality is Auto, a chosen number is a ceiling: when Auto steps down to
Mobile or Low, the Room uses at most 8 or 4. Such a step down is sticky:
Auto steps back up only after 240 consecutive frames under 40 % of the frame
budget and at least 10 s, so it does not bounce between 16 and 8 lights with a
rebuild each way. A fixed quality tier honours the choice. The chosen option names
the number in use when it differs, for example **16 (8 now)**, and Auto shows
its tier's number, for example **Auto (8)**. Changing
the budget rebuilds the Room's lights at once, without a cross-fade. Measured
in headless Chrome on an M4 Pro, the switch and its first frame took 110–200
ms, so expect a visible hitch when you change it during a show.

It is a display setting of one viewer, like quality, work light and camera.
It sends no show command and changes no projection, settings scope or output.
The browser keeps the choice with the quality tier in local storage, so each
device keeps its own (`tolglow.studio.room-view`). The Mac app keeps one copy
for the machine and hands it to every show window, because the page's storage
changes with each launch and a show folder can move to another Mac. There is no REPL equivalent,
because nothing in the show changes and the REPL holds no handle on a viewer's
renderer. A REPL reads the rendered result only indirectly, through the
`:preview.perform/center-rgb` observation ([browser observations](browser-observations.md)).
The renderer itself takes `setLightBudget(n)` (`null` for Auto), and
`getTelemetry().lightLod` reports the split. After `npm run studio:build`,
`lein run -m tolglow.qa.studio-browser room-light-budget` lights 20 heads in a
preview show, picks each budget in headless Chrome, checks the Room's full
lights and reloads to check the restored choice.

## Limit agent changes to a running parameter

By default, agents share two changes per musical bar for each running instance and parameter. For example, if one agent sets a wash level and another starts a ramp on the same level, a third change receives `:rate-limited`. The admitted ramp can still finish. A set that leaves the value unchanged and a retry of an accepted command spend no additional allowance. Push and REPL performers can still move the control. A parameter bound to a lighting-budget ceiling follows the existing ceiling policy, including its rules for tightening and loosening that ceiling.

From the REPL of a running show, set the allowance to three with:

```clojure
@(show/submit! runtime :settings
   {:scope :agent-rate-limits
    :values {:retargets-per-bar 3}
    :source {:adapter :repl}})
```

The owner acknowledges the setting immediately and uses it when the transport enters a new bar. Nudging the transport back to an adjacent bar retains that bar’s original allowance. Zero prevents new ordinary agent retargets. Saving the show preserves the setting. Loading it starts fresh counts.

In **Perform → Autonomy → Agent goals**, edit **Retargets per bar** and apply the change. The panel shows both the allowance for the playing bar and the configured allowance for the next new bar. Expand **Rate-limited retargets** to see which agent sessions have tried to exceed it. Counts accumulate during the running show and reset on restore. Up to 64 source rows are retained, with further sources counted together.

Read the same values from the running REPL:

```clojure
(select-keys (:agent-rate-limits (show/snapshot runtime))
             [:bar :current-retargets-per-bar :next-retargets-per-bar
              :refusals :other-refusals])
```

Studio submits the same settings command through Transit at `POST /api/settings`. It includes the runtime ID, epoch and the configured value the operator began editing. The editor also checks the show ID before applying a reply. If a second operator saves first, the first editor sees the conflict and can review the new value before applying another change.

## Limit what agents schedule

The show owner limits agent schedule posts (#831, setting scope
`:agent-event-limits`, `tolglow.agent-event-limits`). Events count in the bar
they fall due: 16 per bar from all agents and 8 per agent session, 4 looks
(persistent launches) per bar, 1 mood change per bar and 2 per phrase,
1 palette change per phrase, at most 128 pending agent events and 8 own
cancellations per phrase (standing down is never refused). An agent cannot
end a look another agent launched until a bar after it started. A batch over
any limit is refused whole as `:rate-limited`, naming the limit. Human
sources are never counted. A mood change is an `auto/configure` that starts or
reconfigures auto, scheduled or applied at once through `configure_auto`;
pending and applied changes count, a withdrawn one does not, and stopping
auto is never limited. A changed per-bar limit applies from the next bar, a
per-phrase one from the next phrase.

```clojure
(:agent-event-limits (show/snapshot runtime))   ; limits in force, next limits, this bar's counts
(show/submit! runtime :settings {:scope :agent-event-limits :values {:looks-per-bar 2}
                                 :source {:adapter :repl :session-id "repl"}})
```

Studio: Perform → Autonomy → Agent goals → "Agent schedule limits" shows this bar's
agent events by source and edits each limit. A save names the value it was
edited from (`:expected-event-limits`) and is refused as
`:stale-agent-event-limits` when another operator changed it first; a REPL
change reaches the open panel.

## Schedule events and ramps on the beat clock

Both surfaces read and change one projection: `:schedule` in the show
snapshot. The shared commands are `:schedule/post`, `:schedule/cancel`,
`:schedule/move`, and direct actions carrying `:at`, `:in` or `:grid`, such as
`:param/ramp`. Positions and durations are zero-based beats, bars and phrases
on the transport. [Beat-clock scheduling](scheduler.md)

From the REPL, ramp Ember's level and launch a cue two bars ahead. Then read
the projection that Studio shows:

```clojure
(def planned
  @(show/post-events! runtime
     [{:id "ember-swell" :label "Ember swell" :op :param/ramp :cue-id :ember
       :param :level :to 0.9 :over {:bars 4} :curve :ease-in-out}
      {:id "ice-in" :label "Ice in" :op :cue/launch :cue-id :ice :in {:bars 2}}]))

(:event-ids planned)
(show/schedule runtime :compact)
(:ramps (show/schedule runtime))
```

In **Perform**, the cue panel's **Scheduled** list shows **Ice in · beat …**
with **Cancel**, and the running **Ember swell** ramp with its target, end beat,
progress bar and **Stop**. Studio reads `[:show :schedule]` from the same
snapshot. Select **Stop** on the ramp. The level holds where the ramp left it.
Read the outcome back in the REPL:

```clojure
(last (:recent (show/schedule runtime)))
;; => {:event-id "ember-swell" :status :cancelled :reason :operator-cancel ...}
```

Studio's **Stop** and **Cancel** submit `{:op :schedule/cancel :event-ids [id]}`.
Studio and the REPL are operator surfaces, so they can cancel or move any
event. An agent can only change what it posted. Studio draws a ramp's progress
bar from the projection's `:start` and `:end` and the transport beat. Its knob
keeps showing the committed value until the ramp commits, because the ramp is a
frame overlay.
The REPL equivalent is `(show/cancel-events! runtime {:event-ids ["ice-in"]})`.
While a ramp runs, moving the **Level** control on Ember's active card cancels
it. `:recent` then records `:reason :human-override`, and the control keeps the
value you set.

A refusal looks the same from both sides. A batch with one invalid event, such
as an unknown curve, returns `:status :rejected :code :invalid-schedule` with
`Event <index>: …` and schedules nothing.

**On the timeline.** The **Timeline** panel in Perform draws the same schedule
around now: pending events to the right of the centre line, fired ones to the
left, ramps as bars with their easing curve. Read what it draws with
`(show/timeline runtime {:bars 8})`. Select an event and choose **Cancel
event**, or a running ramp and **Stop ramp**. Both submit the same
`:schedule/cancel` by event ID, and the outcome appears in
`(:recent (show/schedule runtime))` and as a cancelled marker on the timeline.
An event cancelled from the REPL moves on the open timeline in the same way.
After a loop or seek, fired and completed outcomes stay left of the centre
line, because the owner moves their `:at-beat` in `(:recent (show/schedule
runtime))` with the transport; the REPL and Studio read the same rebased beats.
[Musical timeline](timeline.md)

**Takeover velocity.** Post a second `:param/ramp` on Ember's level while the
first runs. The newcomer starts from the first ramp's position and velocity
(#896): `(:handover (first (:ramps (show/schedule runtime))))` is that
velocity per unit of the new ramp's progress, and the Timeline bar draws the
same curve from the projection's `:shape`, including the swing past the start
when the old ramp was moving away from the new target; the swing is shed
within the old ramp's span (`:handover-decay`). Studio draws a bar's curve
clipped to a tenth beyond its box, so a large swing is cut off on the bar
while the output follows it; that is a tracked display gap.

**Drag onto the timeline.** Drag a cue pad onto the Timeline ahead of now and
Studio posts one `:schedule/post` with `{:op :cue/launch :cue-id id :at {:beat
b} :launch …}`, the same event `(show/post-events! runtime [{:op :cue/launch
:cue-id :ember :at {:beat 160} :launch {:mode :one-shot :duration {:bars 4}}}])`
posts. It appears in `(:upcoming (show/schedule runtime))` with the cue name as
its label. Dragging a pending event along the lanes submits `:schedule/move` by
event ID, the command behind `(show/submit! runtime {:op :schedule/move
:event-id id :at {:bar 72}})`; dragging it off the lanes or pressing Delete
cancels it. An event posted or moved from the REPL moves on the open timeline.
Studio refuses a drop behind now; the owner refuses a position that has passed
by the time the command arrives, and Studio shows that refusal.

**Tracked gaps.** Studio cannot author a ramp, parameter set or other non-cue
event on the timeline. Use the REPL, an agent or a reactive action. Push does
not display the schedule yet. Close these gaps when an operator can post any
scheduler action from Studio and Push shows the same upcoming list.

## Keep agents off a control you touched

A control a performer touches is held against agents while it is touched and
for a grace after release, ending on a bar line
([#854](https://github.com/tolgraven/tolglow/issues/854)). The common data is
`:holds` in the `:schedule` projection; the common commands are the human
writes that already override a ramp (a Studio, Push, X-Touch, MIDI or REPL
`:param/set`, an opacity write, a `:variable/set`, a gesture) and the
`:agent-holds` settings scope. [Performer holds](scheduler.md#performer-holds-and-the-order-of-writes-on-one-line)

From the REPL, write Ember's level as a performer and read the hold Studio
shows:

```clojure
@(show/submit! runtime {:op :param/set :instance-id ember-id :param :level :value 0.4})
(:holds (show/schedule runtime))
;; => [{:destination {:target :param :instance-id ember-id :param :level}
;;      :source {:adapter :studio ...} :touched? false :touched-beat 130.0 :until-beat 136.0}]
(:holds (show/schedule runtime :compact))   ; what inspect_schedule gives an agent
;; => [["<ember-id>/level" 136.0]]
```

While an agent works the show (this tab's chat, or an agent's event in the
schedule), the cue panel's **Scheduled** list in **Perform** has a collapsed
**Held from agents (N)** entry. Open it to see **Held from agents: <instance>
level · until beat 136**, or **· while touched** while a gesture is still open,
such as a Push 3 encoder being turned. **Clear** removes one hold and **Clear
all** removes every hold; both send `{:op :holds/clear}`, as the REPL does:

```clojure
@(show/clear-holds! runtime)                          ; every hold
@(show/clear-holds! runtime {:target :param :instance-id ember-id :param :level})
```
 An agent's
`schedule_events` or `set_parameter` on that parameter before beat 136 is
refused with `:code :human-held`, and an event it posted earlier that falls due
inside the hold records `{:status :cancelled :reason :human-held}` in
`(:recent (show/schedule runtime))`; the Scheduled list shows the same outcome
on the timeline. Change the grace for the whole show (whole bars, 0 to 16):

```clojure
@(show/submit! runtime :settings {:scope :agent-holds :values {:grace-bars 2}})
```

Feedback runs both ways: a hold started from Studio's **Level** control appears
in the REPL projection, and one started from the REPL or a Push appears in
Studio's list, because both read the owner's projection. To check what an
agent sees at each step, read [the `humans` section](#read-the-show-as-an-agent-sees-it).
Two agent sessions posting to the same parameter on the same beat resolve by
admission order. The later one's outcome names the winner in `:by`.

A human's ramp holds its parameter until it ends and then for the grace, and an
agent cannot end a held instance through a macro stop or a lighting scene
change either. Studio's group opacity control and REPL `:group/apply` hold each
member's opacity. An agent's group opacity write is refused if the selection
includes a held member, leaving every member as it was.

**Tracked gaps.** Studio has no control for the grace yet; use the REPL or a
settings request ([#835](https://github.com/tolgraven/tolglow/issues/835) adds
it with lanes). Studio lists holds but does not mark the held control itself on
its card. Whether Push 3 and X-Touch encoders send gestures, so that a hold
lasts while touched rather than for a grace after each value, has not been
checked on hardware.

## Rate the last agent change

A like, dislike or keep is one owner command, `:preference/signal`
([#838](https://github.com/tolgraven/tolglow/issues/838)). The owner binds the
press to the newest agent change in its credit window, which is the current and
previous bar, or the phrase for a section-level change. It counts beats, so a
tempo change between the change and the press keeps the credit. A press with no
other operator input in the last 4 bars is kept with weight 0. Accepted presses
are appended to the `tolglow-preference/1` ledger. `start!` writes to
`~/Library/Application Support/Tolglow/Preferences/ledger.jsonl` on macOS, or
`$XDG_STATE_HOME/tolglow/preferences/ledger.jsonl` elsewhere. Set
`:preference-ledger` to choose another file, or to false to keep none.

```clojure
(show/preference! runtime :dislike {:reason :too-busy})
;; => {:status :accepted :event-id "pref/…" :weight 1.0
;;     :bound {:command-id "…" :op :cue/launch :bar 12 :beat 49.0}}
(show/preference-ledger runtime)   ; path and writer counts
```

Studio's command palette and the HTTP API (`POST /api/actions/invoke` with
`agent/like`, `agent/dislike` with an optional `reason`, or `agent/keep`, each
with an optional `decision-id`) send the same command. A Push
or MIDI button bound to those registry actions sends it too. An agent's own
press is refused (`:operator-only`).

The owner also records what an operator's own action implies, with no press
needed. Ending an agent's look is an `undo` of its launch. Writing a
parameter the agent wrote in the current phrase is an `override` when the
value goes back against the agent's change, with the difference as its
magnitude. Otherwise it is a `demonstration`, as is any write to an agent's
look. A knob candidate reroll, keep or discard rates that candidate. An agent's
look that plays for a phrase without the operator ending it is a `survival`
event, positioned at the beat it got there. Only played beats count: a stopped
transport, a seek or loop, a paused or faded-out look, or one not started yet
adds nothing. It weighs 1 when the operator gave any input, a press included,
between the launch and that beat, and 0 otherwise. A press on the launch rates
it instead, so it gets no survival. These
events come from the same commands Studio, Push and the REPL already send, so
the surfaces need nothing new.

Auto or the energy autopilot an agent configured acts for that agent, so their
launches and the agent's `configure_auto` request count as the agent's changes. A rehearsal take can
write its own ledger (`rehearsal/run-take` with `:preference-ledger`), and
`:observe-frame` can script operator presses. Replaying the same seeds and
presses writes the same ledger.

A quantised launch is credited from the beat it starts. A seek or loop back
clears the earlier changes. While the transport is stopped the beat stands
still, so the last change and the last input stay current until it plays.

A press from Studio's command palette or keyboard shows a toast naming the
change it counted for and its zero-based bar, for example "Liked the agent's
cue/launch at bar 12.", and says when it weighs 0. The REPL gets the same
`:bound` and `:weight` in the receipt.

Gaps: a Push or MIDI button gets no confirmation on the device yet. Real Push
qualification is open.

## Play the showcase timeline

The [showcase show](showcase-show.md) plays its recorded timeline through the
same scheduler projection. Start it from the config
(`lein run --config tolglow.showcase/config` autoplays and loops) or from the
REPL with `(showcase/play! runtime {:loop? true})`. Studio's cue panel lists
the timeline's upcoming events, labelled **Launch …**, **End …** or with the
ramp's parameter, and shows each running ramp with **Stop**. Cancelling one
there records `:operator-cancel` in `(:outcomes (showcase/status player))`.
The second timeline, `showcase/after-hours`, plays the same way with
`(showcase/play! runtime {:timeline showcase/after-hours})`, or with
`lein run --config tolglow.showcase/after-hours-config`.

**Tracked gap.** Studio cannot start, stop or loop the timeline, and its
waveform binds and spatial-volume launches are direct commands that never
appear in the Scheduled list. Use `showcase/play!` and `showcase/stop!` from
the REPL. Close this gap when the Studio timeline in
[issue #646](https://github.com/tolgraven/tolglow/issues/646) can load and
play a timeline document.

## Turn one knob across several cues

Both surfaces read one projection, `:knobs` in the show snapshot, and send the
same owner commands: `:knob/create`, `:knob/link`, `:knob/unlink`,
`:knob/set`, `:knob/nudge`, `:knob/rename` and `:knob/remove`. Each link in the
projection carries its `:resolved` value with `:text`, `:unit` and, for beat
ratios, the exact `:ratio`, plus the destination's `:current` value, `:status`
and `:shared-with`. [Linked knobs](linked-knobs.md)

From the REPL, link a knob to two running cues and turn it:

```clojure
(require '[tolglow.knobs :as knobs])
@(show/submit! runtime :command
   {:op :knob/create :knob-id :look :name "Look"
    :links [{:id "sat" :destination {:kind :param :cue-id :ember :param :level} :range [0.2 1.0]}
            {:id "rate" :destination {:kind :lfo :cue-id :ice :param :level :field :period}
             :range [2 1/2] :quantize {:ratios :preferred}}]})
(:links @(show/submit! runtime :command {:op :knob/set :knob-id :look :value 3/7}))
(map (juxt :id (comp :text :resolved)) (:links (knobs/knob-view (:model @(:state runtime)) :look)))
;; => (["sat" "0.543"] ["rate" "1 beats"])
```

A refusal reads the same from both sides: linking a missing parameter returns
`:status :rejected :code :invalid-knob` with the reason, and the knob keeps its
previous links. A destination that disappears later stays in the projection as
`:status :dangling` with a `:reason`.

In Studio, **Perform → Live → Multi-params** shows the same knob: the slider, and one line per
link with the label, a shape glyph, resolved text and any status. Moving the
slider sends `:knob/set`; **Add destination**, and in an opened line the range
fields, **Direction**, **Curve** and remove, send `:knob/link`, `:knob/unlink` and `:knob/remove`. After the REPL turns the
knob, the open slider and values follow from the projection. A refused link
shows its reason in the panel. [Studio walkthrough](linked-knobs.md#using-it-from-studio)

A Push encoder bound to the knob (Push 3 `:encoder-bindings` `{:target :knob}`,
or the Push 2 `:knob-page`) sends the same `:knob/nudge`, and its display shows
the knob's value and resolved link texts from the same projection
([Push](linked-knobs.md#push)).

Every linkable type reads and edits the same way on both sides (#667). From
the REPL a choice, a switch and a vector link look like any other, with an
optional `:envelope` that smooths the knob for a stepped link:

```clojure
@(show/submit! runtime :command
   {:op :knob/link :knob-id :look
    :link {:id "shape" :destination {:kind :param :cue-id :typed :param :shape}
           :range [:dot :wave] :envelope {:attack {:beats 1} :release {:beats 1}}}})
```

Studio's **Add destination** offers the same destinations, labelled by type,
with a value list for a choice, off/on for a switch, component text for a
colour or vector, the schema's grid under **Steps** and **Attack** and
**Release** fields, and sends the same `:knob/link`. An envelope move runs on the owner's beat
clock and settles on the plain step at the knob value, so the REPL, Studio,
Push, looks and agents end on the same step after the same turns, and a REPL knob with a vector link shows its resolved value on
the open page. The `knob` agent tool sends the same `:knob/*` commands, and a link to a stepped
destination gets the same typed default envelope (`knobs/default-envelope`)
from the REPL, the agent tool, Studio's picker and the generator. That changes
the REPL's previous default: a REPL link to a stepped destination now smooths
unless it passes `:envelope {}`.

A continuous link can follow with bounded acceleration (#914). From the REPL
add `:accelerate` to its envelope, as in
`:envelope {:attack {:beats 1} :release {:beats 1} :accelerate {:beats 1/2}}`;
Studio's **Add destination** offers an **Accelerate** field for a continuous
destination and sends the same `:knob/link`. Both read the move back from the
`:knobs` projection: the link row's envelope text adds "full speed in …" and
`:moving` carries the level while it follows. A turn from either side takes
over the level's position and velocity on the owner.

On a saved row, **Envelope → Save envelope** submits the same `:knob/link`
operation with the existing link's ID and destination, its
`:expected-envelope` and the changed stages in `:envelope-changes`. The
owner merges these fields into the saved link and uses the same moving-link
handoff as a full replacement. A `nil` stage clears that timing. A
concurrent change to the expected envelope, or a link that disappeared or
changed destination, is refused. Other link settings and exact unchanged
durations come from the owner. For example, read the currently committed
destination and envelope and change the attack to exactly 9/2 beats:

```clojure
(let [link (some #(when (= "sat" (:id %)) %)
                 (:links (knobs/knob-view (:model @(:state runtime)) :look)))]
  @(show/submit! runtime :command
     {:op :knob/link :knob-id :look :link (select-keys link [:id :destination])
      :expected-envelope (:envelope link) :envelope-changes {:attack {:beats 9/2}}}))
```

The REPL can read the Studio edit in the same `:knobs` projection. A REPL
edit refreshes the open timing fields when there is no unsaved draft. An
open draft based on an older envelope can reload the current timings before
saving again. [Saved link envelopes](linked-knobs.md#using-it-from-studio)

**Tracked gaps.** Push binding is proven on virtual Push 2/3 replays, not on
hardware, and the native Push 2 display does not draw knobs yet
([issue #666](https://github.com/tolgraven/tolglow/issues/666)). Studio edits a
non-numeric link's endpoints by linking it again from the picker, not inline
in the row.

## Edit a vector's components on Push encoders

A numeric `:vector` that Studio draws as a ring, XY pad or XY pad with a Z
fader (#655) has one encoder per component on Push while it is open (#813).
Touch the vector's encoder: its components move onto that encoder and the
ones to its right (or as far right as they fit), one each, even when the bank
under them is full. The takeover stays open while any of its encoders is
touched and for `:linger-ms` (1000) after the last lift, so a finger can move
to the next component. Then the encoders edit the bank again; the bank was
never changed. Turn on `:vector-encoders` in the connection:

```clojure
(show/connect-device! runtime :push-2 {:session-id "push2" :input-index 1 :output-index 1
                                       :native-display? true :vector-encoders true})
(show/connect-device! runtime :push-3
  {:session-id "push-a" :user-mode? true :expression-mode :poly-aftertouch :layout captured
   :encoder-bindings {:e2 {:param :offset} …}
   :vector-encoders {:encoders [:e0 :e1 :e2 :e3 :e4 :e5 :e6 :e7] :buttons [:b0 … :b7]}})
```

The common command is the owner-resolved relative edit `param/nudge`. Each
detent on a taken encoder sends one, naming its component. The show moves
that component of the committed vector by the component's step (or a
hundredth of its range), clamped to its bounds (a component's own bounds
within the vector's), and rounds integer components. With Shift (`:fine?`)
it moves one DMX code of the patch, as the Push scalar encoders do, else a
tenth of the step. It commits the result as the ordinary `param/set`, so it
is validated, recorded and treated as a human override like one. The REPL
sends the same nudge, or the whole vector:

```clojure
@(show/submit! runtime {:op :param/nudge :instance-id id :param :offset :component 2 :detents 3})
@(show/submit! runtime {:op :param/nudge :instance-id id :param :level :detents -1 :fine? true}) ; a number
@(show/submit! runtime {:op :param/set :instance-id id :param :offset :value [0.5 0.5 0.55 0.5]})
```

A nudge that names an unknown instance or parameter, a vector without a
valid component, a number with one, a non-numeric parameter or a detent
count that is zero, fractional or above 1024 is rejected with
`:code :invalid-nudge` and its reason; nothing changes. A nudge whose result
equals the committed value, such as a spin past a bound, is accepted with
`:changed? false` and commits nothing: no revision, no history entry, no Live
recording. A replayed command ID returns its receipt and commits nothing
again; the same ID with other arguments is refused with
`:command-id-conflict`.

Feedback in each direction:

- **Push to Studio and the REPL.** A Push turn commits a `param/set`, so the
  running card's ring and `(get-in (show/snapshot runtime) …)` show the new
  component. The show records it as a human override.
- **Studio or the REPL to Push.** The display reads the committed vector on
  every refresh. Push nudges resolve against the committed value under the
  owner lock, so a Studio set or REPL edit queued between Push turns is kept,
  and every detent counts however the owner drains its queue.
- **The open takeover at the REPL.** It is device state:

  ```clojure
  (require '[afterglow.control.devices.session :as device-session])
  (get-in (device-session/snapshot device) [:local :tolglow.surface.push/vector :open])
  ;; => {:instance-id … :param :offset :start 2 :touched #{2} :until nil …}
  (get-in (device-session/snapshot device) [:local :tolglow.surface.push-2/vector-shown :vector-encoders])
  ;; the display projection last sent (Push 3: :tolglow.surface.push-3/vector-shown)
  ```

  `device` is the return value of `show/connect-device!`, or
  `(get @(:devices runtime) "push2")`.
- **Display.** The taken columns of the device view become one row per
  component (the vector with its `:component`), and the view carries
  `:vector-encoders`. Studio's Push display draws the touched group as one
  ring control over the taken encoders. The native Push 2 display
  (`tolglow.surface.push-2-display`) draws each component's readout and a bar
  in its ring colour.
- **LEDs.** On Push 2, the upper-row button under each taken encoder
  (CC 102–109) lights in the entry of the device's own palette (read at
  connect, pad entries left out) nearest its component's colour: saturated
  rust, green, blue and lilac. The touched one pulses (channel 9) from dark
  to that colour. On Push 3, optional captured `:buttons` light on their
  captured channel in the nearest default-palette entry (`:pad-leds` replaces
  it), white while touched; no component uses the touched white.

`tolglow.surface.push-vector-encoders-test` replays recorded Push 2 and Push 3
MIDI through the surface layer with capture transports. A full bank spreads
a four-component ring onto four encoders, each encoder edits only its
component, and the LED bytes, display views and native display frames are
checked. When the takeover closes, the exact bank is back. Push turns in
flight with a Studio set keep every detent and the Studio edit. A bank page,
the knob page, Accent and the end of the linger close the takeover before the
next turn. `tolglow.param-nudge-test` covers the nudge at the owner.

**Tracked gaps.** Not verified on a physical Push 2 or Push 3. The upper-row
button colours and pulse after Live has owned the device, the Push 3 User Mode
button LEDs (channel and value meaning) and the linger length need the
hardware run. Studio still edits a vector with the whole value (the gap
below), so a Studio drag built on a stale copy can still send a Push edit
back. Studio draws the group as a ring only while one of its encoders is
touched; during the linger each column shows the whole vector with its
component badge. Vector components do not start encoder gestures, so a touch
does not hold a modulated vector the way it holds a scalar
([issue #813](https://github.com/tolgraven/tolglow/issues/813)).

## Save and recall knob looks

Studio, Push and the REPL read `:knob-presets` in the show snapshot and send
`:knob-preset/capture`, `:knob-preset/recall` and `:knob-preset/clear` with a
`:slot` from 0 to 7. [Knob looks](linked-knobs.md#knob-looks)

```clojure
(show/submit! runtime :command {:op :knob-preset/capture :slot 0})
(:links @(show/submit! runtime :command {:op :knob-preset/recall :slot 0}))
(map :state (:slots (:knob-presets (show/snapshot runtime))))
;; => (:selected :empty :empty :empty :empty :empty :empty :empty)
```

In Studio, **Perform → Mix → Knob looks** (below Multi-params) lists the same eight slots.
**Save**, **Recall**, **Overwrite** and **Clear** send those commands with the
shown slot as `:expected`. A REPL save or recall changes the strip on the next
snapshot, and a Studio recall moves the knobs the REPL reads. Saving into a
saved slot without `:overwrite? true` returns `:code :knob-preset-occupied` and
Studio shows the reason. On Push, the top pad row of the knob-look overlay
sends the same commands.

**Tracked gaps.** Slots have numbers, not names. Physical Push 2 and Push 3
evidence is pending in [issue #547](https://github.com/tolgraven/tolglow/issues/547).

## Link control surfaces and move their session box

Both surfaces read one projection, `:control-surfaces` in the show snapshot, and
send the same owner commands: `:control-surface/link`, `:control-surface/unlink`
and `:control-surface/bank`. Devices send `:control-surface/attach` and
`:control-surface/detach` when they connect and disconnect, and their bank
buttons send `:control-surface/bank` too. `:logical` lists every link and every
unlinked surface with its `:window`, `:span`, content `:size`, last window
(`:limit`) and, per member, the cells it shows. The follow setting lives at
`[:settings :controllers :surfaces :follow-selection?]`.
[X-Touch surfaces and links](xtouch.md#surfaces-links-and-the-session-box)

From the REPL, attach two units, extend the main unit with the extender to its
right, page the window and read it back:

```clojure
(show/connect-device! runtime :x-touch {:session-id "xt-main" :input-index 0 :output-index 6
                                         :effect-group-view :manual})
(show/connect-device! runtime :x-touch {:session-id "xt-ext" :input-index 5 :output-index 11
                                         :extender? true})
@(show/link-surfaces! runtime "desk" ["xt-main" "xt-ext"])          ; or {:mode :mirror}, {:mode :follow :offset {:x 1}}
@(show/bank-surface! runtime "desk" :next)                           ; :first :last :previous ...
@(show/bank-surface! runtime "desk" {:reveal [:group [:manual :mix]]})
(map (juxt :id :mode :window) (:logical (:control-surfaces (show/snapshot runtime))))
;; => (["desk" :extend {:x 16, :y 0}])
@(show/submit! runtime :settings {:scope :controllers :values {:surfaces {:follow-selection? true}}})
```

In Studio, **Perform → Group mixer → Surfaces** shows a session box per link or
unlinked surface: its name and mode, "Strips 17–20 of 20", and ⏮ ‹ › ⏭ bank
buttons. **Link** joins two unlinked surfaces (extended to the right or left,
mirrored, or followed one page to the right) and **Unlink** dissolves a link. Group rows on a surface are outlined
and badged with the surface and strip (`xt-main 3`); **In the mix** outlines and
badges the cards whose cue strip is on a surface. With **Follow selection** on,
focusing a group's volume, opening a group, or opening a card moves each surface
that holds that strip to the page that shows it. A bank button on the hardware,
a REPL move and a Studio move all update the open session boxes and both units.
A refused move (an unknown surface, a cell that is not on it) shows its reason;
a follow move for a cell a surface does not hold is ignored quietly.

Each logical surface also carries a committed layout state (#706 slice 2):
the encoder mode, its page, the selected strip and flip, under `:layout` in
each `:logical` entry. The X-Touch PAN, SEND, PLUG-IN, USER, EQ/INST, SELECT
and FLIP buttons, `show/surface-layout!` and Studio's encoder mode menu in the
session box all commit `:control-surface/layout`:

```clojure
@(show/surface-layout! runtime "desk" {:encoder-mode :plug-in :selected [:cue :ember]})
(:layout (first (:logical (:control-surfaces (show/snapshot runtime)))))
;; => {:encoder-mode :plug-in, :page 0, :selected [:cue :ember], :flip? false}
```

The session box's menu shows the mode that a button press on the unit
selected, and its tooltip names the page, the selected strip and flip.

An X-Touch group or master fader move while touched updates the committed
level. Release creates one edit in `(show/operator-history runtime)` and
Studio's **Operator history** panel. Undo and Redo use that same edit tree.
The REPL and Studio can set the same levels through
`:effect-groups/level-set` and `:master/set`. A later write to a level
blocks history from overwriting it. The physical motor check remains on
[#310](https://github.com/tolgraven/tolglow/issues/310).

**Tracked gaps.** Studio has no form for up/down links, follow offsets other
than one page, or a member's non-default viewport; the REPL accepts all three.
Studio shows the selected strip only in the menu's tooltip and cannot select a
strip or page the encoders itself (the REPL and the unit can). A Studio page component is not yet a surface of its
own (#706 slice 5). Close these gaps when Studio can place a member anywhere and
a Studio grid can mirror or follow a Push page.

## Shape an LFO from a band of the input

Both surfaces read `:audio-lfos` in the show snapshot and send the same owner
commands, `:audio-lfo/configure` and `:audio-lfo/remove`. The LFO's waveform,
`:audio/<id>`, is in the same picker catalog as every other waveform, and a
parameter LFO bound to it is the ordinary `:modulation-bind`.
[Audio-shaped LFOs](audio-shaped-lfo.md)

```clojure
@(show/submit! runtime :command {:op :audio-lfo/configure :lfo-id :bass :name "Bass"
                                 :config {:band :bass :extract :envelope :morph {:bars 2}}})
(select-keys (tolglow.audio-lfo/lfo-view (:model @(:state runtime)) :bass)
             [:status :band-label :progress :last])
```

In Studio, **Connections → Audio LFOs** shows the same LFO: status, level,
confidence, pitch and lateness, the source band's last window and the morph
from the previous shape to the target. **Analysed to** shows the extraction's
last analysed beat and optional cycle guard from `(:last (lfo-view …))`.
**Apply**, **Remove** and **Add audio
LFO** send the commands above; an invalid setting from either side is refused
with the reason and the previous configuration stays. A REPL configure
appears in the open panel on the next snapshot. Set the guard using
`:tail-guard {:beats x}` in the REPL. Studio can read the applied guard and
preserves the setting when it applies other configuration changes.

A linked knob drives an LFO's band and morph time through an `:audio-lfo`
destination ([Linked knobs](audio-shaped-lfo.md#linked-knobs)). The REPL sends
`:knob/create`, `:knob/link` and `:knob/set`; the Studio card's **Link knob**
sends the same `:knob/link` or `:knob/create`, and its sliders send `:knob/set`
as the Multi-params panel does. Both read the knob in `[:knobs :knobs]` and the LFO's
`:knobs` list, so a REPL turn moves the card's slider and band, and a Studio
link appears in `(audio-lfo/lfo-view model :bass)`.

```clojure
@(show/submit! runtime :command {:op :knob/link :knob-id :sweep
                                 :link {:id "band" :destination {:kind :audio-lfo :lfo-id :bass :field :band}
                                        :range [:sub :full]}})
@(show/submit! runtime :command {:op :knob/set :knob-id :sweep :value 0.5})
```

In **Connections → Audio input**, **Clock drift** reads the live capture
metrics at `[:metrics :clock-drift]`, the same values the REPL sees through
`tolglow.audio.capture/status`. Device-clock tracking shows the estimated ppm
and applied timestamp correction. It marks timing invalid when the tracker
falls behind or exceeds its bound. A capture overflow or discontinuity can also
invalidate timestamps even while the clock estimate stays locked. Host-clock
sources report **host clock**.
When a capture ends, **Last clock drift** labels its retained reading. An
unavailable reading displays a dash unless capture has flagged its timing
invalid. A disconnected Studio session displays a dash.
Physical driver cadence and timestamp accuracy remain open on [#912](https://github.com/tolgraven/tolglow/issues/912).

**Tracked gaps.** Window, mode, smoothing and silence policy are not knob
destinations. Physical input and recorded material are open on
[issue #676](https://github.com/tolgraven/tolglow/issues/676).

## Route instrument stems to cues

Both surfaces read the capture status (`:features :stems`, `:config :stems`)
and change ordinary show data: an event subscriber matching
`{:type :audio/onset :emitter-id :stem/<id>}` for onsets, and a signal patch
route from `stem/<id>/level` for levels. `tolglow.audio.stem-routes` builds and
reads both for the REPL and Studio. [Instrument stems](stems.md)

```clojure
(require '[tolglow.stems :as stems])
@(:receipt (stems/route-onset! runtime :kick :flash))
@(:enabled (stems/route-level! runtime :guitar :breathe :level))
@(:enabled (stems/route-knob! runtime :guitar :sweep)) ; a linked knob as the destination
(stems/view runtime)
```

In Studio, **Connections → Audio input → Instrument stems** shows a card per
stem with its level, onset lamp, onset and bleed counts, gate and routes.
**Launch on onset**, **Drive with level** and **Turn knob with level** save the
same subscriber and patch routes; the patch bay offers the same linked knobs
under **Lighting cue** and keeps a knob route when it saves; a route added from the REPL appears on the card, and a route
added on the card appears in `(stems/view runtime)` and in the patch bay. An
unknown cue or a parameter outside its bounds is refused by the subscriber or
patch save with its reason, and the previous routing stays.

**Tracked gaps.** Studio cannot choose a recording for the `:file` input or
edit a stem's detector settings beyond its preset (it keeps any set from the REPL); the REPL can.
Physical interfaces and latency stay open on
[issue #675](https://github.com/tolgraven/tolglow/issues/675).

## Generate a knob and keep it

Both surfaces read `:knob-candidates` in the show snapshot and send the same
owner commands: `:knob-candidate/generate`, `/reroll`, `/audition`, `/link`,
`/unlink`, `/keep` and `/discard`. The projection carries the candidate's seed,
character, score, explanation, recipe and links resolved at the swept value,
or the reason too few parameters were eligible, plus the Room audition's value
and draft revision. Agents use the same commands through the `knob_candidate`
tool or the `knob` tool. [Generated knobs](generated-knobs.md)

Candidates draw numbers, integers, colours, vectors, choices and switches
(#667). `:types` restricts them from the REPL
(`{:op :knob-candidate/generate :seed 3 :types ["choice" "switch" "number"]}`)
and `types` from the `knob` tool, and the recipe records it; Studio shows the
result. Studio's **Add a destination** sends the same
`:knob-candidate/link` a REPL edit does, and the sweep then auditions it. The
Room shows where the candidate settles at the sweep value, envelopes left
out, and the projection and the open panel show the same value.

From the REPL, generate one, sweep it in the Room, reroll and keep it:

```clojure
@(show/submit! runtime :command {:op :knob-candidate/generate :seed 11})
@(show/submit! runtime :command {:op :knob-candidate/audition :value 1.0})
@(show/submit! runtime :command {:op :knob-candidate/reroll})
@(show/submit! runtime :command {:op :knob-candidate/keep :name "Lift"})
;; Later, or after a reload: the same links from the kept knob's recipe.
@(show/submit! runtime :command {:op :knob-candidate/generate :from-knob "generated-1"})
```

In Studio, where linked knobs are called multi-params, **Perform → Live →
Multi-params** has **+ Multi-param** and three character buttons in its
header, and a draft card with a sweep slider, one line per link (shape glyph,
value; hover for range, curve, explanation and **Drop**), **Keep**,
**Reroll** and **Discard**. A kept knob's card has an icon button that regenerates it from its
recipe. The Room banner reads **Suggested multi-param** while one is
auditioned. A REPL generation or audition moves the open panel and slider. A
refusal reads the same from both sides: auditioning with no candidate returns
`:status :rejected :code :no-candidate`, and applying the candidate's Room
draft as a scene returns `:code :preview-draft`.

Destinations an existing knob drives are left out of a fresh candidate and of
every reroll on both sides. Only the REPL and the agent tool can opt in with
`:include-knob-driven? true`. A restart drops the candidate everywhere, and an
audition whose cues were all released is refused with `:no-running-cues`.

**Tracked gaps.** A Push encoder cannot sweep a candidate yet (it reuses the
linked-knob Push binding, which waits on an Afterglow adapter change). Close
this gap when a Push encoder sweeps the same candidate in the Room
([issue #667](https://github.com/tolgraven/tolglow/issues/667)). Studio has no
cue, seed, type or `:include-knob-driven?` control (chosen here after Joen asked
on 2026-12-08 that settings be inferred or left to agents) and does not show a link's `:shared-with`, and
its Room view does not yet compare `:frame-revision` with `:draft-revision`, so
it can show the previous value's frame for a frame or two during a sweep
([issue #737](https://github.com/tolgraven/tolglow/issues/737)).

## Take or dismiss the checkpoint from before the update

A show folder opened in the Mac app keeps its own recovery, named by its
`.tolglow-folder-id`. The working and prior checkpoints that desktop shows
autosaved to the shared directory before that change are frozen once, at the
first Mac folder claim, and offered to every Mac show folder as `:legacy` and
`:legacy-prior`; they are never restored at startup. Both surfaces read
`show/recovery-status` and call the same functions; Studio reaches them through
`/api/show/checkpoints`, `/api/show/checkpoints/restore` with `kind legacy` or
`legacy-prior`, and `/api/show/checkpoints/dismiss-legacy`. [Show files](show-files.md#the-checkpoint-from-before-per-folder-recovery) · [Issue #742](https://github.com/tolgraven/tolglow/issues/742)

```clojure
(select-keys (show/recovery-status runtime) [:checkpoints :folder])
@(show/load-latest-show! runtime :legacy)   ; restore it into this folder
(show/dismiss-legacy-recovery! runtime)     ; or stop offering both to every folder
```

In Studio, **Restore show** lists **Checkpoint from before the update** and
**Previous session from before the update** with their saved times, **Restore**
and **Dismiss**, each behind a confirmation, and its **Show folder** section
explains the identity file. A note above the view says when one is waiting,
with the saved times, and, on a folder's first open, what `.tolglow-folder-id`
is; a closed note stays closed after a reload. After a REPL restore or
dismissal the waiting note in an open Studio goes away with the next state
frame. After a Studio restore, `show/recovery-status` no longer lists them in
any folder. A refusal reads the same: once taken, the REPL restore throws
naming the folder that took them, a second dismissal returns false, and
Studio's **Dismiss** shows "The checkpoint from before the update is no longer
offered". While one window is restoring, the other's restore or dismissal is
refused with `:legacy-busy` on both surfaces.

Studio's own REPL session (**Open Clojure REPL**, `/api/repl/eval`) binds
`runtime` to the same show map that now carries its recovery owner; before
#742 that map lacked it, so `show/recovery-status` returned nil there.
Checked by `test/tolglow/desktop_test.clj` through the real desktop entry point,
Studio's routes and the REPL session, by Studio's event tests, and by
`lein run -m tolglow.qa.show-folder` in headless Chrome. No foreground Mac
window has shown the note yet.

## See device sessions that are still closing

A restore, import or restart retires every connected device session. Each
session closes on its own lane, off the lighting frame, so a stuck display or
MIDI write holds only that session. Both surfaces read the same
`:status :device-retirement` map from the snapshot. A connect of an ID that is
still closing is refused with `:code :device/closing`, and the latest refusal
from any caller is kept as `:last-refusal` until that ID connects again.
[Output presentation](output-presentation.md#preview-and-studio-consumers) · [Issue #226](https://github.com/tolgraven/tolglow/issues/226) · [#905](https://github.com/tolgraven/tolglow/issues/905) · [#907](https://github.com/tolgraven/tolglow/issues/907)

```clojure
(get-in (show/snapshot runtime) [:status :device-retirement])
;; => {:pending 1 :retired 3 :failed 0 :reopen-failed 0 :abandoned 0 :late 0 :refused 1
;;     :closing #{"push-3"}
;;     :last-refusal {:session-id "push-3" :code :device/closing
;;                    :message "Previous device session is still closing"}}
```

Studio's **Connections → Device sessions** panel shows the counters, each ID
still closing, the last close or reopen error, and the last refused connect
with the REPL's message, its `:code` as `:device/closing` and the session ID.
A REPL refusal appears in an open Studio with the next state frame, and a
successful REPL connect of that ID clears it there.

A connected session whose CoreMIDI lease ends (endpoint removed, helper
exited) retires itself through the disconnect path and is counted as
`:lease-lost`, with `:last-lease-loss {:session-id :reason}`
([#1124](https://github.com/tolgraven/tolglow/issues/1124),
[#1130](https://github.com/tolgraven/tolglow/issues/1130)).

### Reconnect a retired MIDI controller

Studio may reopen retired MIDI controller sessions (Push 2, Push 3, Push 3 MIDI,
X-Touch, Seaboard, generic MIDI) whose connect options were plain data; OSC,
sensors and sessions built with injected transports, displays or callbacks
reconnect at the REPL (operator decision on
[#928](https://github.com/tolgraven/tolglow/issues/928)). Both surfaces send
the same request, with the show session it was chosen in, and read the same
`:status :device-reconnect` projection. An explicit `disconnect-device!`
forgets the session, so it is no longer offered.

```clojure
(get-in (show/snapshot runtime) [:status :device-reconnect])
;; => {:sessions [{:session-id "xt-ext" :kind :x-touch :state :reconnectable}]}
(show/reconnect-device! runtime {:session-id "xt-ext" :runtime-id (:id runtime)
                                 :expected-epoch (:epoch (show/snapshot runtime))})
;; => {:status :accepted :operation :reconnect :session-id "xt-ext" :state :connecting}
```

The open runs on its own thread; the session shows `:connecting` and then
`:last-result`. Refusals carry the same message and `:code` on both surfaces:
`:invalid-request`, `:stale-show-session`, `:device/unknown`,
`:device/connected`, `:device/closing`, `:device/restoring` (a restore's own
reopen is pending), `:device/connecting` and `:device/repl-only`. Studio's
**Device sessions** panel lists each retired session with its state and a
**Reconnect** button for the reconnectable ones.

Checked by `tolglow.studio.output-isolation-test`, Studio's event tests
(`tolglow.studio.device-retirement-test`), and
`dev/studio/device-retirement-qa.mjs` against `tolglow.qa.device-retirement-studio`
in headless Chrome with a captured-output show: a blocked Push display write, an
import, the session listed as closing, the REPL's refusal shown with its message
and code, release, the closed count rising, and the refusal clearing after a
REPL connect. No foreground window, iPad Safari or physical device was used.

## See a query whose sampling is behind

Studio's timeline, pad previews and development panels read query surfaces
that the show samples from each committed frame. Each sample runs on a small
bounded pool, off the frame owner and the stream's delivery worker. When a
sampler overruns the delivery deadline (50 ms) or every sampler thread is
busy, the clients that lease that query receive their other fields and the
query's last completed result marked `:stale`. Other clients are not held back.
Studio says so under the timeline and in the pad preview notice, for example
"The timeline is still being sampled; showing an earlier sample." A last sample
that failed reads as unavailable instead. The REPL reads the same marker,
including the frame of that earlier sample, and the counts behind it.
[Studio state stream](state-stream.md#query-sampling) · [Issue #906](https://github.com/tolgraven/tolglow/issues/906)

```clojure
(require '[tolglow.studio :as studio])
(studio/query-sampling runtime)
;; One map per attached Studio server:
;; => [{:totals {:completed 812 :failed 0 :late 1 :skipped 37 :busy 0}
;;      :threads {:active 1 :live 1 :max 8}
;;      :queries {[:timeline/view {:bars 8}]
;;                {:counts {:completed 3 :failed 0 :late 1 :skipped 37 :busy 0}
;;                 :in-flight? true :frame 1840
;;                 :stale {:reason :late :frame-number 1840}}}}]
```

Gap: Studio shows the marker on the timeline and pad previews only. Other
query readers, such as development panels, show their last result without
saying it is behind, and Studio does not show the counts. Pad samples are in
frame order only among one Studio server's leases. Push feedback, and a second
Studio server on the same show, read the pad service in their own order and
rely on [#919](https://github.com/tolgraven/tolglow/pull/919) to keep a lagging
reader within the frame budget. Checked by
`tolglow.studio.state-stream-test` and `tolglow.studio.output-isolation-test`.

## Let the show wander with a section plan

Both surfaces send the same `:auto` request (`POST /api/auto` from Studio,
`show/submit! runtime :auto …` at the REPL, `configure_auto` for agents) and
read the same `:auto` projection in the snapshot: `:enabled?`, `:config`, the
current `:section` and the last decision's `:reasons`. [Auto show](auto-show.md)

From the REPL, start the R1o example's plan, read the section and the last
decision, then hand one look to yourself:

```clojure
(require '[tolglow.automation.red-show :as red-show])
@(show/submit! runtime :auto (red-show/auto-config 217))
(select-keys (:auto (show/snapshot runtime)) [:section :reasons])
;; Any edit of an auto look hands it over; auto never ends it again.
@(show/submit! runtime :command {:op :param/set :instance-id "<auto instance>" :param :level :value 0.4})
```

In Studio, **Perform → Autonomy → Let it wander** shows **Keep the section plan
(red, purple, quiet, strobe)** for a plan started at the REPL and a status line
such as **Section quiet · Moving in darkness**. Ticking **Vary marked
parameters within their ranges** and pressing **Start auto** sends
`:randomize {:params :marked}` with `:keep-plan? true`; the REPL then reads the
same four sections with the palette kept. A REPL stop turns the header to
**Auto mode · off** and the plan stays on offer. A refusal reads the same from
both sides: a count of 70 returns `:status :rejected` with `Invalid auto config:
Count must be an integer from 1 to 64 at [:count]`, Studio shows that message,
and the committed config is unchanged. Checked in headless Chrome by
`tolglow.qa.auto-show-browser`.

**On a musical line (#767).** The same request with `:at` waits on the beat
scheduler and applies on its line before auto decides there. The common data
is the `:auto/configure` event in `show/schedule` and the snapshot's
`[:auto :pending]` (event ID, label, due beat, enabled?, source) and
`[:auto :section-end-beat]`:

```clojure
@(show/submit! runtime :auto (assoc (red-show/auto-config 218) :at :next-phrase))
(get-in (show/snapshot runtime) [:auto :pending])
@(show/submit! runtime :command {:op :schedule/cancel :event-ids ["<event-id>"]})
```

In Studio, **Start or stop** (Now, Next bar, Next phrase, Next section line)
makes **Start auto** and **Stop auto** send the same `:at`; the pending change
appears under the buttons and on the timeline with an **auto** icon, and its
**Cancel** sends `:schedule/cancel`. A REPL post appears in the panel's list; a
Studio post appears in the REPL's `[:auto :pending]`; a cancel from either side
empties both; an immediate stop from either side withdraws it. A refused `:at`
(a position a bar or more behind, no section playing; Studio's **Next section
line** chosen while none plays is sent and refused the same way) returns
`:status :rejected` with its message to both. A position less than a bar
behind applies at once with `:late? true :late-beats` in the receipt. Agents send `configure_auto` with `at` and read it back with
`inspect_schedule`. Checked by `tolglow.automation.configure-at-test` (REPL and
agent paths through the real owner), Studio's event tests and
`tolglow.qa.auto-show-browser` in headless Chrome.

**Authoring the plan (#217).** Both surfaces send the same `:auto-plan` edit
(`POST /api/auto/plan` from **Perform → Autonomy → Plan the wandering**,
`show/submit! runtime :auto-plan {:plan …}` at the REPL) and read the same
`[:auto :config]` projection:

```clojure
@(show/submit! runtime :auto-plan {:plan {:sections (:sections (red-show/auto-config 217)) :max-lit 6}})
(policy/plan (get-in (show/snapshot runtime) [:auto :config]))   ; tolglow.automation.policy
```

A REPL plan saved while auto is off appears in the editor (**2 sections · 3
colours**). A Studio edit that adds a section and sets the lit limit reaches
the REPL's config. A refusal reads the same: a section whose cues name `ghost`
returns `:status :rejected` with `Invalid auto plan: No saved cue :ghost at
[:sections 2 :config :scope]`, which Studio shows under **Save plan**, and the
saved plan is unchanged. Checked by `tolglow.automation.auto-plan-test`,
Studio's `auto-plan-test` and `tolglow.qa.rehearsal-browser` (headless Chrome).

**Stale agent suggestions (#670).** `configure_auto` and `schedule_events` take
`suggestion {basis {auto-session}, from, until}`, and the REPL's `:auto`
request and `:schedule/post` command take `:suggestion` with the same meaning.
Every receipt names the basis after it. Both read the session from
the snapshot's `[:auto :session]`. A refusal is `:code :stale-suggestion` with
a `:reason` on both. Studio sends no suggestion, because an operator's action
is never stale. [Auto show](auto-show.md#stale-agent-suggestions-670)

**Tracked gaps.** Studio's plan editor cannot edit section intervals, launch
modes or parameter ranges; it keeps the ones the REPL saved. The REPL
reads which instances were handed over only from the reasons of the decision
that noticed it. Push has no auto-mode control. Close these when a performer can
build a plan in Studio and start or stop auto mode from Push, both reading the
same projection ([issue #217](https://github.com/tolgraven/tolglow/issues/217)).

## Who issued a command

Precedence, ownership and agent limits read one field: the command's
`:source`. The show assigns it from the transport. Studio's HTTP commands are
`{:adapter :web :session-id <tab>}` whatever the request claims, except that a
request claiming `{:adapter "agent"}` is downgraded to
`{:adapter :agent :session-id "http/<session>"}` and loses edit history (other
routes, such as REPL evaluation, keep the operator's rights). Agent
tool calls are `{:adapter :agent :session-id <conversation> :run-id <run>}`;
`POST /api/agent/tool` with the listener's agent credential calls the same
`show/dispatch-tool!` as `{:adapter :agent :session-id "http-agent/<session>"}`. REPL
helpers use `{:adapter :repl :session-id "repl"}`. [Who may schedule, cancel
and move](scheduler.md#who-may-schedule-cancel-and-move)

Read the committed source of any command from the REPL, including one sent
from Studio:

```clojure
(get-in @(:state runtime) [:model :control :history command-id :command :source])
(map :source (:upcoming (show/schedule runtime)))
```

Studio's Scheduled list names each event's and ramp's poster from the same
`:source`: this tab, another Studio tab, `agent <session-id>` (an HTTP agent
is `agent http-agent/<session>`), the REPL, or a device adapter (#930). The
HTTP agent credential itself is listener state, not show state: Studio's
**Connections → HTTP agent credential** and the REPL's
`(studio/agent-credential web)` list the sessions that used it, and Studio's
Revoke and `(studio/revoke-agent-credential! web)` refuse it live while
operator sessions keep working. [Seeing and revoking HTTP agents](studio-ui.md#seeing-and-revoking-http-agents).

The source also decides who may change the lighting budget. Chat and
`show/dispatch-tool!` may tighten it but not loosen it past the operator's
setting.
Studio's **Output budget** panel and `show/submit! runtime :settings` stay
unrestricted. A refusal returns `:code :agent-budget-loosening` with the
loosened paths in Chat's tool result and in the REPL acknowledgement.
The same holds for a limit bound to a cue parameter (#901): an agent's
parameter write, launch, stop, cue or effect revision, knob turn, macro or
staged draft apply that would raise what the limit reads is refused, directly
or when its scheduled step fires. The command data is the ordinary owner
command; Studio's `/api/command` and `show/submit! runtime :command` stay
unrestricted because their source is the web surface or the REPL. A refused
scheduled step shows as `:rejected` in `(:recent (show/schedule runtime))` and
in Perform's schedule list.
Auto, the energy autopilot and an event subscriber an agent set up launch as
that agent, so they hit the same limits (#1517). Perform's **Let it wander**,
**Plan the wandering** and **Energy autopilot** rows, and Debug's subscriber
list, tag them with the agent's session. The REPL reads the same marks:
`(get-in (show/snapshot runtime) [:auto :configured-by])`,
`[:autopilot :configured-by]` and `[:event-subscribers :agent-owners]`.
[What Chat may change](group-lighting-scenes.md#what-chat-may-change)

**Tracked gap.** The **Output budget** panel shows the current budget, which
may be the agent's tighter value, and does not show the operator setting that
caps the agent. It does not mark a bound limit an agent has lowered through
its cue parameter, or say which agent write was refused; the refusal is only
in the tool result, the REPL acknowledgement and the schedule's recent
outcomes. Neither surface can switch
`tolglow.lighting-budget.agent-policy/policy` without code. Close this when
Studio shows both values and the operator can choose the policy from Studio
and the REPL ([issue #835](https://github.com/tolgraven/tolglow/issues/835)).

An HTTP agent on the agent route and the REPL use one command and read one
projection. The REPL form of a route call is

```clojure
(show/dispatch-tool! runtime "launch_cue" {:cue-id "ember"}
                     {:conversation-id "http-agent/claude" :run-id "turn-1" :command-id "http-agent/claude/1"})
```

Its acknowledgement is the route's JSON body; a refusal is HTTP 422 with the
same `:code`. The agent's scheduled events appear in Studio's scheduled list
and in `(show/schedule runtime)`, whose entries carry its source, and the
operator may cancel them from either side. The agent reads operator events with `inspect_schedule`.

Studio's scheduled list labels each entry `by agent http-agent/<session>`,
and both surfaces list the HTTP agents using the credential and revoke it
live; see [Who issued a command](#who-issued-a-command) (#930).

## Ask a proposer backend what it would schedule

Every agent backend answers the same request (#826,
`tolglow.integrations.proposer`). From the REPL, build one request from the
committed show, send it to a backend and read the admitted proposals or the
refusal code. Nothing is posted; post a chosen proposal with
`tolglow.integrations.agent-wire/post-proposal!` and the returned `:revision`.

```clojure
(require '[tolglow.integrations.proposer :as proposer])
(def model #(:model @(:state runtime)))
(def obs (show/agent-observation runtime {:profile :compact :session "local"}))
(def exchange (proposer/request (model) {:request-id "w-1/local" :source {:adapter :agent :session-id "local"}
                                         :obs (get obs "token") :context obs
                                         :deadline-beat (+ 8 (get-in (model) [:transport :beat]))}))
(proposer/propose! (proposer/http :local "http://127.0.0.1:8765/propose") exchange model)
;; => {:ok? true :proposals [...] :revision 412 :ms 640} or {:ok? false :code :late ...}
```

Studio has no proposer view yet. Reviewing proposals, refusals and their
sources in Studio belongs to the operator controls in
[issue #835](https://github.com/tolgraven/tolglow/issues/835).

## Apply one agent decision

An agent's decision (#853) cancels, moves and posts in one owner command,
`:schedule/decide`: the parts apply in that order or, if any fails, not at
all, with the failing part named (`move 0: …`). The command ID is
`<session>/<decision id>`, so a repeated delivery gets its first receipt and
the same ID with other parts is refused as `:command-id-conflict`. The host
refuses first, without reaching the owner, a session lacking the `:control`
scope, an untimed launch or ramp without `:immediate`, a millisecond duration and a
stale basis (`agent-wire/check-basis` against the request record).

```clojure
(require '[tolglow.agent-decision :as decision])
(decision/decide! runtime {:id "d2" :cancel [{:event-ids ["a"]}] :move [{:event-id "b" :at {:bar 8}}]
                           :events [{:op :cue/launch :id "lift" :cue-id :wash :at {:bar 4}}]}
                  {:session "chat-1" :scopes #{:control}})
;; => {:status :accepted :cancelled ["a"] :moved [{:event-id "b" :due-beat 32}] :event-ids ["lift"] ...}
```

A decision can also configure, ahead of its schedule parts and in the same
all-or-nothing step: `:configure [{:kind .. :request .. :at ..}]`, where the
kind is `:auto`, `:autopilot`, `:budget`, `:lighting-scene` or
`:energy-scene` and the request is what that kind's agent tool takes
(`configure_auto`, `configure_energy_autopilot`, `set_lighting_budget`,
`set_lighting_scene`, `configure_energy_scene`). Each part goes through its
tool's owner message, so the budget and #901 policies apply unchanged, and a
refused part refuses the decision with its own code on the ack (for example
`:agent-budget-loosening`) and its path under `:details` (`[:configure 0]`).
An accepted receipt lists what each part did under `:configured`. Configure
needs the `:configure` scope, and a decision holds at most 8 parts. Only auto
may wait for a line (`:at`); a timed budget, autopilot or scene part is
refused as `:timed-configure-unsupported`. Auto takes `configure_auto`'s
`{:configuration ..}` or the bare configuration. Millisecond timing anywhere
in a request (`{:ms ..}`, `:interval-ms`, `:duration-ms`) is refused.

```clojure
(decision/decide! runtime {:id "d3" :configure [{:kind :budget :request {:limit 0.6}}]
                           :events [{:op :cue/launch :id "lift" :cue-id :wash :at {:bar 4}}]}
                  {:session "chat-1" :scopes #{:control :configure}})
```

A decision can author looks as data with the `:author-data` scope: `:author
[{:kind :effect :definition ..} {:kind :cue :cue ..}]`, at most 4. Each is
published as `publish_effect` or `put_cue` would publish it, and they go
first, because a definition is checked on the compile worker before it
commits. The rest of the decision is submitted only once every one is
accepted, so its post can launch what it authored. A refused definition
refuses the decision with `:path [:author i]` under `:details`. Definitions
published before a refusal stay, launched by nothing. The receipt lists them
under `:authored`. A repeated delivery publishes nothing again. Generator code
(a non-`dsl` tier) is refused here.

The same decision in its documented form, `tolglow-agent-act/1` (`post`
groups of events, `cancel` selectors, `move`, `configure`, `author`), is the
chat agent's `decide` tool and `show/agent-decide!` in the REPL. Both resolve
textual and observed IDs as the other tools do, check `basis.obs` against the
session's observations (any later commit but the decision's own
publications refuses it as stale), and lower with `agent-decision/lower-act`:
a group's ID and intent tags go on each of its events (the scheduler's
`:group` and `:intent`), `cancel {group}` and `cancel {intent}` select by them,
`{mine true}` this session's own events, and `configure` takes
`configuration` with `at` or `at_line`. A group's `until`, `on_failure`,
`guard` (var, `no_event`, `human_idle` and `budget` predicates), `check`,
`rank` and `optional` lower to the scheduler's keys (docs/scheduler.md), a
cancel-rest group without an ID taking `<decision>/<index>`. What has no
owner message yet is refused by name, never dropped: section and `for_bars`
guards, other `no_event` types and cancel by position are
`:needs-scheduler-extension` (#645); `look-views`, `transient` and `atomic
false` are `:unsupported-part`. `audition true` on an authored effect or cue
returns under `:audition` the look it adds, measured after the decision
applied with `show/hypothetical-look` at four positions across its first bar
(beat 0 and each quarter bar, from one committed state;
`show/decision-audition`). An effect is heard through a cue that launches
it, the decision's own or a registered one. A cue the decision already
launched is in the baseline, so audition a cue before its launch is due. It
runs on the caller's thread, about 25 ms for the author example; a reading
that fails, or a receipt over 256 KiB, comes back `unavailable` with a
reason. `inspect [{what id offset limit}]` (fixtures, effect,
cue, instance, schedule, lighting; at most 4) changes nothing: the receipt
carries the views under `:inspect`, read from the same projections as
`inspect_show`, `inspect_schedule` and `inspect_lighting` after the rest of
the decision applied (`show/decision-inspection`). A decision that only
inspects never reaches the owner.

Studio's Perform view lists the latest 24 decisions, newest first, in the
Autonomy group's "Agent decisions" row: the agent's note (or what the
decision did), its parts, the session and the bar, and, opened, what became
of it (applied, queued, or refused at a named part with the reason), the
events it posted and the looks it published. The row's square is the latest
outcome, amber while an earlier one in the list was refused. Every outcome is
listed, host and lowering refusals and unresolved IDs included, except an
inspect-only decision: `agent-decision/record!` keeps it with
`show/record-agent-decision!` in the runtime (not the show; not saved), and
the projection shows only the current show session's. A queued decision that
is sent again after the owner answered shows the answer. The
REPL reads the same list as `(:agent-decisions (show/snapshot runtime))`. An
agent's `inspect_show` leaves it out: it has its own receipts, and another
session's are not its business. The list is read only: what a decision posted
is cancelled or moved through the schedule like any other event. The tool
holds `agent-decision/chat-scopes` (what its other tools already allow, not
generator code). A launch or a ramp needs `at`, `in` or `grid` without the
`:immediate` scope; only a set or an end may apply `now`. The tool names a
decision without an `id` by its run and tool call, so a redelivered call gets
its first receipt. An owner that has not answered within the timeout gives
`:pending` (the decision is still queued), not a refusal.

```clojure
(show/agent-decide! runtime {:id "d4" :post [{:group "lift" :events [{:op "cue/launch" :cue-id "wash" :grid {:bars 1}}]}]}
                    {:session "repl"})
```

A master or blackout write (`master/set`, `blackout/set`, a ramp on the
master) is refused as `:human-authority`, and an event on a scene or
show-control instance as `:operator-protected`; the code is on the ack and on
the event's error. Agent quotas are the #831 limits ("Limit what agents
schedule").

Each event the decision posts keeps its decision ID, and its outcome in the
recent list carries it as `:decision-id`. The session's next observation
lists its own recent outcomes under `feedback`, each with its `decision`,
`event`, `status`, `reason` and `at_beat`
(`(tolglow.agent-observation/feedback-section model {:session "chat-1" :salt salt})`);
other sessions' outcomes and session IDs stay out.

Studio shows the outcome as ordinary schedule changes (who posted each event
and its fate in the recent list). **Tracked gap.** Studio has no list of a
session's decisions yet, and no agent tool sends a decision; both stay on
[issue #853](https://github.com/tolgraven/tolglow/issues/853).

## Rehearse a passage with the agent

A rehearsal uses no command of its own: the recorded agent sends
`configure_auto` (with `at` the section line) and `schedule_events` through `show/dispatch-tool!`, stems
enter through `show/audio-callbacks` and are routed with `tolglow.stems`, and
Push gestures are ordinary commands with a Push 3 source. Whatever reads those
reads the rehearsal. [Rehearsal](rehearsal.md)

From the REPL, review both modes, or play one in real time on a running show:

```clojure
(require '[tolglow.rehearsal :as rehearsal] '[tolglow.rehearsal.passage :as passage])
(println (:report (rehearsal/club 670)))
(println (:report (rehearsal/concert 670)))
;; On a show started with (rehearsal/room-model p), Studio open:
(rehearsal/play! runtime (passage/concert 670 :b))
```

In Studio, during `play!` (or `tolglow.qa.rehearsal room <port> …`) the show
is an ordinary running show: the Room renders its committed frames, **Perform →
Autonomy → Let it wander** reads the agent's mood as the running auto config and
section, and the schedule lists the posted anchors and the chorus build. A
Studio action meanwhile (Stop auto, a cue launch) goes through the same owner;
the agent's next section line reconfigures auto again. A refusal reads the
same: an anchor posted after its bar comes back from `schedule_events` with the
scheduler's "has already passed" message in the agent log. Checked so far
through Studio's own projection only: `tolglow.qa.rehearsal room 18871 club 670`
sampled `/api/state` every 4 s and read the auto section (drive, lift, none in
the breakdown and quiet) and the running looks while the agent's four changes
were accepted 0–0.1 beats after their lines. The Studio page was not opened in
a browser for this.

**Blind take comparison (#840), REPL only.** A pair is two club takes that differ only in the agent's seed. A rater session shows the pairs with a seeded left/right order and hidden repeats. Each choice is appended as a `blind-ab` event to the same `tolglow-preference/1` ledger the show writes presses to (see [Rate the last agent change](#rate-the-last-agent-change)). Pass a path to use another file:

```clojure
(require '[tolglow.rehearsal.pairs :as pairs])
(def pair (pairs/make-pair 670 [1 2]))           ; runs both takes; (:runs pair) holds them for clips
(def session (pairs/new-session [pair] {:seed 3 :rater "op-1" :role :operator :viewpoint :front-of-house}))
(pairs/pending session (pairs/read-ledger))
(pairs/choose! session "t0" :left)
(pairs/reliability (pairs/read-ledger) "op-1")
```

Clips render after the session: `clip-passage` replays one take (checked against its sequence ID) and keeps a bar window of committed frames with their L0 flashing and strobe meters, and `room-clip.mjs` renders the written file:

```clojure
(pairs/write-clip-passage! "target/clips/a.json" (pairs/clip-passage pair :a {:from-bar 16 :bars 2}))
;; CHROMIUM_PATH=… node dev/preview/room-clip.mjs --passage target/clips/a.json --from-bar 16 --bars 2
```

Gap: there is no Studio review panel and no audio in the clips yet. Both are tracked on #840.

**Arm, start, stop and review (#670).** **Perform → Tools → Rehearse with the
agent** and the REPL call the same `tolglow.rehearsal.session` functions
(`GET /api/rehearsal`, `POST /api/rehearsal/{arm,start,stop,review}`):

```clojure
(require '[tolglow.rehearsal.session :as session])
(session/arm! runtime {:mode :club :seed 670 :replace-show? true
                       :agent {:outage {:from-section 2 :mode :silent}}})
(session/start! runtime)
(session/stop! runtime)
(:review (session/status runtime))   ; flags, agent changes, phrasing, repetition, continuity
(session/restore! runtime)           ; the show arming replaced (add :discard-edits? true after edits)
```

Arming loads the rehearsal show through the ordinary restore, so it asks for
confirmation (**Replace the open show with the rehearsal show**,
`:replace-show? true`) unless this session loaded the show itself. A Studio arm,
start and stop is read back by `session/status` at the REPL (`:stopped`,
transport stopped, the agent's receipts). A REPL arm appears in the open panel
(**Armed · concert take b · seed 7 · bar 0 of 32**). Studio's **Restore … from before the rehearsal**
brings back the saved show, and the REPL reads it (the red show with its
plan). A refusal reads the same: arming without the confirmation returns
`:status :rejected` with `Arming loads the rehearsal show and replaces the
open show…` on both. The review is the
headless seeded replay of the same passage, seed and agent options, computed
off the lighting deadline. A concert review compares both takes. Checked by
`tolglow.rehearsal.session-test` and `tolglow.qa.rehearsal-browser` in headless
Chrome; not on iPad Safari or a foreground display.

**Tracked gaps.** The review measures the seeded replay, not frames recorded
from the real-time run (only that run's receipts are kept). Push cannot start
a rehearsal. The operator's listening and viewing review in the Room is still
to come ([issue #670](https://github.com/tolgraven/tolglow/issues/670)).

## Record signal tracks

The common data is the show model's signal track store
(`[:extensions :tolglow.signal-tracks/store]`), written by the
`:signal-tracks` message (`{:op :put :bundle b}`, `{:op :remove :id id}`).
Recording itself is a frame observer on the same runtime, so whatever Studio
or the REPL sends while it runs (a Push grab, a stem route, a stop) is
recorded the same way. [Signal tracks](signal-tracks.md)

For a selected cue launch, arm `tracks/attach-run!` with the launch command
ID, submit the usual `show/submit! :command`, then call `tracks/finish!`
after the instance ends. The recorder attaches the signals to the actual
`show/live-runs-record` take. `tracks/store!`, `tracks/recordings`, and
`tracks/summary` use the same show storage as rehearsal recordings.
[Record a selected run take](signal-tracks.md#record-a-selected-run-take-from-the-repl)

A stored recording survives a show save, checkpoint and restore made from
either side, since both save through the same show file.

**Tracked gaps.** Studio cannot start or stop a recording, list stored
recordings, read a track's per-grid summary or choose tracks for a sharing
package; Push cannot either. The store is in every snapshot's model export but
has no projection. Close these when Studio reads `tracks/recordings` and
`tracks/summary` through the same operations
([issue #885](https://github.com/tolgraven/tolglow/issues/885)).

## Zoom the timeline from Push

Turn the assigned encoder clockwise to zoom closer or counterclockwise to see a wider window. Each detent sends `:timeline/zoom` to the show that owns the Studio timeline. The owner applies the same bounded steps as Studio's zoom controls. The view preference sits outside operator history.

On Push 2 the default is the otherwise free top-left encoder, CC 14, labelled **Tempo Encoder** in Ableton's MIDI map. Tolglow's existing BPM and master bindings still use CC 15 and CC 79. Set `:timeline-zoom-encoder` on `show/connect-device!` to another free relative encoder CC to move the binding. An existing mapping at CC 14 keeps priority. [Ableton Push 2 MIDI map](https://github.com/Ableton/push-interface/blob/main/doc/Push2-map.json)

Push 3 uses its captured User Mode layout. When you capture the top-left encoder, name its turn `:tempo` in `:layout :encoders` to select it by default. An existing binding stays in use. For a differently named free encoder, pass its captured ID, for example `:timeline-zoom-encoder :left-aux`. With MPE enabled, the encoder turn must use a fixed channel outside the zone's rotating member channels. Set `:timeline-zoom-encoder false` on either device to disable the mapping. [Push 3 capture and connection](push-display-packaging.md)

## Navigate operator history from Push

Press **Undo** to move back one committed edit in the same show history Studio displays. **Shift + Undo** moves forward when the current step has one redo branch. At a fork, the Undo button lights briefly. A connected display says **Choose a redo branch in Studio**. Open **Operator history** in Studio, preview a step, then choose **Apply to show** to switch branches.

Push 2 uses the native Undo CC 119 when the connection leaves it free. Push 3 uses a free `:undo` button in its captured User Mode aftertouch layout, or the configured staged Undo button. Set `:history-button` on `show/connect-device!` to a free Push 2 button CC or a captured Push 3 button ID to move this binding. Set it to `false` to disable general Show history navigation on that connection. A shared staged Undo button keeps its staged behavior while the cue is staged, through the button lift. [Operator history](https://github.com/tolgraven/tolglow/issues/510)

## Stage a cue before launching it

A staged cue waits with its own parameter values and renders nothing until it launches. In Studio, open a cue's actions (long press, or Shift + F10 on a focused cell) and choose **Stage and adjust**. The staged card appears under the cue grid in **Perform → Cues**. Each slider release records one edit. Colour, choice and unbounded parameters use the shared parameter controls and are set without a history step, as on a running cue. **Undo** and **Redo** on the card move only through that cue's own steps in the shared operator history, the same tree that **Operator history** shows. **Launch now** launches immediately. When the launch grid is set, **Launch on bar** (or the chosen grid) launches at the boundary. **Cancel** discards the stage without launching. [Issue #477](https://github.com/tolgraven/tolglow/issues/477) · [Operator history](https://github.com/tolgraven/tolglow/issues/510)

The REPL submits the same commands. History edits need a trusted operator, which the REPL passes as the separate authority argument and Studio receives from its listener:

```clojure
(def me {:operator-id "repl/me"})

@(show/submit! runtime {:op :cue-stage/open :cue-id :ember :stage-id "warm"})
@(show/submit! runtime {:op :cue-stage/edit :stage-id "warm" :param :level :value 0.35} me)
(show/staged-cues runtime)
;; => [{:stage-id "warm" :cue-id :ember :status :staged :params {:level 0.35} ...}]

(let [{:keys [current-id position]} (show/operator-history runtime)]
  @(show/submit! runtime {:op :history/undo :expected-cursor current-id
                          :expected-history-position position} me))

@(show/submit! runtime {:op :cue-stage/launch :stage-id "warm" :grid {:bars 1}})
;; or {:op :cue-stage/cancel :stage-id "warm"}
```

A controller that groups an encoder turn sends `:gesture/begin`, `:gesture/sample` and `:gesture/end` with `:stage-id` in place of `:instance-id`. `:param/set` with `:stage-id` changes a staged value without a history step. A stage is not an instance and has no instance ID. Its parameters are history targets of their own kind, `[:staged-param stage-id param]`, registered with Afterglow's edit history, and their changes are `:cue-stage/param-changed` events. History steps on a stage carry `:stage-id` in `show/operator-history` and in Studio's projection.

Launch semantics are shared. The launch is an ordinary `:cue/launch` admitted at once or through the grid queue, so it takes its place in intake order with every other launch. An encoder gesture still open when the stage launches is committed under its own operator first. A waiting grid launch reads the stage's values when it fires. Direct edits are refused while it waits, but history travel still crosses the stage's steps, so older steps can be undone. After the launch, the stage's history steps belong to the launched instance and stay undoable there. Cancel withdraws a waiting launch and removes the stage's steps from the tree, returning the cursor to the step before them.

A stage follows its cue. When the cue's effect is revised, the stage adopts the new definition: a value outside a narrowed bound is clamped, and other invalid values fall back to the cue's value. `:revised` records each adjusted parameter as `[old new]`, Studio shows it as old → new on the card, and the note clears at the next edit or launch. If the stage was waiting for a grid launch and a value changed, that launch is withdrawn (`:last-launch` reason `:stage-revised`) and the stage returns to editing, so the cue never fires values the operator did not see. A revision that changes a staged value leaves the stage's earlier history steps as dead edges: undoing them, or any older step behind them on any target, returns `:history-conflict`, exactly as when a running cue's parameter is overwritten from outside. When the cue or its effect is gone, the stage turns `:stale` with a reason and withdraws a waiting launch; only Cancel remains. A missed or refused grid launch returns the stage to editing with `:last-launch` naming the outcome, reason and code, and Studio shows that line on the card. Stages are live session state: saving drops them and their steps, and a restart ends them.

Check a refusal from either side: an edit without operator authority returns `:operator-required`, an edit to a stage that is waiting to launch returns `:stage-unavailable`, a launch of an unknown stage returns `:unknown-stage`, and a retried command ID that names another stage or value returns `:command-id-conflict`. Studio shows the refusal message under the staged cards.

Agents cannot stage cues. No agent tool sends `:cue-stage/*`, an agent source is refused with `:agent-refused`, and staging is an operator rehearsal surface. No caller can name a history `:edit-target` directly; a staged cue is addressed by `:stage-id`, which keeps the stage's own checks. `inspect_show` shows the staged cues, which carry no instance ID to address.

To opt in on Push 2, pass `:staged-cue-launch true` to `show/connect-device!` with the native **Delete** and **Undo** buttons free. Its eight encoders control the current bank of staged parameters.

On Push 3 in User Mode aftertouch, pass `:staged-cue-launch {:cancel-button :delete :undo-button :undo}` using two free button IDs from your captured layout. Use `:encoder-bindings` to assign parameters to encoders whose turns and touches are captured. [Device connection options](../src/tolglow/show.clj)

Hold **Shift** as you press a cue pad. Keep holding the pad, release **Shift** for normal encoder increments, then touch and turn an encoder to edit a numeric parameter. Release the pad to launch immediately or on the device's `:launch-grid`. **Delete** on Push 2 or the configured Cancel button on Push 3 discards the stage and withdraws any queued launch. **Undo** and **Shift + Undo** travel the same stage history that Studio shows. [Push staging](https://github.com/tolgraven/tolglow/pull/1042)

Multiple saved presets per cue are tracked in [issue #472](https://github.com/tolgraven/tolglow/issues/472).

## Declare fixture roles

Roles live in the rig and use the rig command Studio's editor already sends:
`(show/submit! runtime :rig (roles/assign rig assignment))` from the REPL,
**Rig → Save** in Studio (`/api/rig`). A declared role is a group to the
target narrowing, so Studio's cue target picker lists it beside patch groups,
and a cue on `{:group-id :front.wash}` launches the same from a pad or the
REPL. A Studio rig save sends role members back as text; the owner resolves
them to the rig's own IDs before it validates, so a layout edit keeps the
roles. An assignment outside the vocabulary is refused with the path of the
bad role, the same receipt on either side. Checked by
`tolglow.rig.roles-test` through the show owner, with Studio's text IDs
simulated; Studio itself was not opened. [Fixture roles](fixture-roles.md)

A lighting scene (**Perform → Lighting scenes**, `:lighting-scene` from the
REPL) on a role-named group uses the rig's declared fixtures. An explicit
fixture list must match the declaration. A rig edit leaves the running scene on
its captured fixtures. Ordinary cue launches and the target picker use the current
declaration. Choose **Apply target** or **Something different** to move the scene
to the current role. If the role is removed, the running scene can still be
released. Fixture ownership is checked when applying the change, so another
controlled scene retains its fixtures. An existing patch or explicit scene group
can use a role-shaped name on a rig that has no declaration for that name.

A Studio rig save sends the editor's draft. A draft that was already dirty
before roles were declared from the REPL does not hold `:roles`, and saving it
drops them; reload the rig in Studio before editing after declaring roles.

**Tracked gap.** Studio cannot show a proposal, edit or confirm roles, read
the role report, or run and review a retargeting; those are REPL operations
in `tolglow.rig.roles` and `tolglow.rig.retarget`. Close this when an operator
can confirm a proposal and see each fixture's role in the rig editor
([issue #858](https://github.com/tolgraven/tolglow/issues/858); review in
#889 for translation).

## Translate a show onto another rig

The deterministic pass (#883) is a REPL operation. It writes a new show
document and a record of every decision; it does not touch the running show.

```clojure
(require '[tolglow.rig.translate :as translate]
         '[tolglow.rig.reference :as reference])
(def result (translate/translate (show/model runtime) :pars-strip)) ; or a target show model
(println (translate/summary result))   ; open, blocked and lost items
(get-in result [:record :digest])      ; same inputs, same digest
;; A run record made on the source rig, for the translated show, on the same beats:
(translate/translate-run-record (show/model runtime) :pars-strip run-record)
```

The translation record (#887) is the same pass as reviewable data,
`tolglow-xrig/1`. Applying it needs no model:

```clojure
(require '[tolglow.rig.xrig :as xrig])
(def source (show/model runtime))
(def r (xrig/record source :movers-pars-pixels))
(println (xrig/summary r))                       ; judgement and operator decisions
(def r (xrig/choose r "d-role-overhead.beam" "to:back.beam"))  ; a hand choice
(xrig/stale r source :movers-pars-pixels)        ; what that invalidated
(def r (xrig/refresh r source :movers-pars-pixels))
(:model (xrig/apply-record source :movers-pars-pixels r))       ; the show, from the record alone
(def translated (xrig/translate-show source :movers-pars-pixels)) ; record saved in the show's extensions
(xrig/saved-record translated)
(xrig/record source :movers-pars {:signals ["audio/low-rms" "audio/energy"]}) ; venue signals (XO3)
```

Each live signal the show depends on (patch sources, audio/sensor/sync event
subscribers) is one `signal` decision (`tolglow.rig.signal-plan`, #886): rebind
when the target has it, else a same-meaning substitute, else a stand-in gated
by `audio/energy` when present; a signal that launches or ends cues waits for
the operator with `hold` as default. The plan is in the record's `"signals"`;
it does not change the translated show yet. A review takes the same
inventory: `{:op :translation/plan :target :movers-pars :signals […]}`, and
Studio's panel lists the signal decisions like the others (it cannot assert
an inventory yet).

A review (#889) runs that pass on a worker beside the running show and keeps
operator edits as human decisions. Studio's Rig & space page sends the same
operation maps (Translation review panel, Transit `POST /api/translation/review`)
and reads the same projection; its edits are logged as `{:adapter :studio}`:

```clojure
(require '[tolglow.rig.translation-review :as review])
(def id (:review-id (review/operate! runtime {:op :translation/plan :target :movers-pars})))
(review/await-ready runtime id 5000)             ; :planning until the worker finishes
(review/operate! runtime {:op :translation/decide :review-id id :decision "d-role-back.pixel"
                          :edit {:choice :candidate :value "to:back.beam"}
                          :actor {:adapter :repl :session-id "me"}})
(review/projection runtime id)                   ; items by cue, lost, counts, edit log
```

Audition and apply are the same maps from both sides (Studio: Audition, End
audition, Apply as new show, Download translated show):

```clojure
(review/operate! runtime {:op :translation/audition :review-id id})   ; cues running at plan time
(review/operate! runtime {:op :translation/audition :review-id id :cue-ids [:wave]})
(review/operate! runtime {:op :translation/audition :review-id id    ; a recorded passage
                          :passage {:from-beat 16 :to-beat 48}})
(show/scene-draft runtime)                        ; :preview {:kind :translation …}, frames rendered
(review/operate! runtime {:op :translation/audition :review-id id :discard? true})
(review/operate! runtime {:op :translation/apply :review-id id :path "/tmp/on-movers.transit"})
```

The audition is an audition-only Room draft whose private show is the
translation on the target rig; live output keeps the committed frame. A
`:passage` replays the run record's takes launched in that beat range
(`show/live-runs-record`), translated with the review's choices, on the
audition's private timeline from the current beat, looping the range; takes
of cues the translation lost or dropped are listed under `:lost-takes`. Studio's
review panel sends the same map from its From beat and to beat fields and
its Audition passage button. The passage follows the show transport: a stopped transport holds it. Apply
writes a new show document with the record in its extensions (Studio cannot
name a path; it downloads `GET /api/translation/review/document`). Opening it
is the ordinary show restore.

`:edit` is `{:choice :pin}`, `{:choice :lost}`, `{:choice :confirm}` or a
candidate. Refusals come back with a `:code` (`:unknown-decision`,
`:not-a-candidate`, `:review-not-ready`, …).

While an audition runs, `{:op :translation/look :review-id id}` (REPL:
`(show/translation-look runtime)`) returns the live frame and the audition's
newest frame, each as a Room snapshot on its own rig. Studio's panel draws
both with the fixed-camera look renderer (`room-look/3`), from the source
rig's three cameras.

**Tracked gap.** Studio's main Room draws the live rig, so a translation
audition shows only in the review panel's look, not in the Room (the draft is
omitted from `:draft-output`) (#889). A lost edit drops the cue (or an
effect's cues) from audition and apply, as an XO2 operator decision in the
record. Pin and confirm hold the current answer of a decision with
candidates as a human choice, so a refresh keeps it; on other decisions they are
only logged. A sharing export of the record
waits for portable packages (#270). Volumes, literal aim points and aim
paths (including `:sync-arrival?`
moves, published again on the target) are translated; an aim computed from
anything else is reported as open (#883).

## Inspect a saved cue on another rig

In **Rig & space → Other rigs → Fixture translation preview**, choose the source show's export,
select a cue and assign each source head to an installed pixel layout. **Inspect
assignments** shows the destination universes and occupied DMX addresses. The
inspector follows the effect version pinned by the source cue. If a target head
is repatched, inspect again for its new addresses.

The REPL reads the same installed patch. With the Wash steps export and the
Showcase rig, ask where Washes 5–7 would land on Tubes 5–7.

```clojure
(require '[tolglow.show :as show])

(let [request {:source (slurp "2023-gig-wash-steps.transit")
               :cue-id :wash-steps
               :target-layouts {:wash-5 :tube-5, :wash-6 :tube-6, :wash-7 :tube-7}}
      result (show/block-assignment-query runtime request)]
  (-> result :result :candidates first :report first :dmx-spans))
;; => [{:universe 2 :start 161 :end 200}]
```

The start and end addresses are both included. To browse cues, supply only
`:source`. When paging through assignments, pass the previous result's
`[:target :patch-basis]` as `:expected-patch-basis`. The REPL reports a changed patch in
exception data with `:code :stale-patch`. Inspection leaves running fixtures under their current cues.

## Audition a zoom substitution

From the trusted REPL, take a committed target model and supply the source head and
its matched target ID. This XR7 slice takes static `:replace` zoom writes on an
effect whose target IDs have already been assigned. The REPL reports
`:output-block-bindings` for direct output bindings, `:reactive-effect` for
reactive inputs, and `:layer-uses-zoom` when a native layer reads or writes zoom.
The returned definitions are scoped
to the chosen target head. They can be inspected before publishing through
the ordinary effect and cue operations. The example uses a target fixture with a
calibrated `:zoom-range-deg` and a demo source with an illustrative calibration.

```clojure
(require '[tolglow.demo :as demo]
         '[tolglow.effects :as fx]
         '[tolglow.rig.capability-substitution :as substitute]
         '[tolglow.show :as show])

(let [model (:model (show/export-show runtime))
      target (first (filter :zoom-range-deg (get-in model [:rig :fixtures])))
      source (assoc (first (demo/fixtures)) :zoom-range-deg [10 50])
      effect (fx/effect :zoom-wash {} (fx/color [0.8 0.1 0.0]) (fx/zoom 0.75))
      cue {:id :zoom-wash :version 1 :effect-id :zoom-wash}]
  (substitute/zoom-candidates model {:source-head source :target-id (:id target)
                                    :effect effect :cue cue}))
```

A source setting of `0.75` requests `40°`. A target range of `[52 20]` in
DMX order uses `0.375` for the same angle. A target range of `[35 15]`
saturates at `35°`. For a fixture without zoom, such as a showcase wash par,
pass that fixture's ID to see the fixed-angle report with the other writes
retained. A predicted look comes from a hypothetical standalone cue launch
and includes the target's lighting budget where enabled. If the cue aims at
an unreachable point, the last zoom report row identifies the matched fixture
and its requested point at the sampled instant. Read it with
`(-> candidate :report peek :aim-report)`. The predicted look also retains
the authored `:aim`. The physical pan and tilt channels stop at the fixture’s
calibrated limits.

### Prefer a fixture fallback order

Pass `:normalized-throws [source target]` to `zoom-candidates` when both aim
points are known. Supply the distances from the respective heads to their aim
points in the same normalization convention for the two rooms. For a cue with
a constant, reachable target aim, `:preserve-footprint` tries to keep the cone
width across a plane perpendicular to the beam at those distances. This uses a
point-emitter model. The report shows the source angle, the requested target
angle and any saturation at the fixture's limits.

With throws `[0.6 0.8]` and a source angle of `40°`, the footprint candidate
requests `30.54°`. The default still requests `40°`. Use the type IDs on the
source and target heads (`:fixture-type-id`) to select a preferred order.

```clojure
@(show/submit! runtime :settings
   {:scope :capability-substitution
    :values {:fixture-pair [:source-profile :target-profile]
             :attribute :zoom
             :order [:preserve-footprint :preserve-degrees :fixed-beam]}})
```

The next `zoom-candidates` call on the committed model puts the first admitted
candidate in `:default` and keeps the other admitted candidates available.
Each edit supplies all three candidate IDs once. Use `:order nil` to clear the
preference for that pair. The show saves up to 128 fixture-type pairs under
`[:settings :capability-substitution]` in the `xrig-rules/1` format. Untyped
fixtures and shows without a preference use the built-in order. An absent throw,
unreachable aim, or native layer that rewrites the aim point falls through
to the next valid candidate.

In **Rig & space → Other rigs → Fixture fallback order**, choose **Zoom** or **Aim**, then
select the source and target fixture types. The selectors list published types,
patched types and types in saved preferences. Use **Up** and **Down** to
reorder the candidates and **Save order**
to apply the edit. **Restore default** clears the saved row. The open panel shows
committed changes from the REPL after the show projection updates. Both paths use
the same settings owner through `:settings` and Transit `POST /api/settings`.
Studio includes the prior saved order with the edit. The owner rejects an edit
if that pair’s order changed before the write, and the panel shows the current
order. In the REPL, use `:attribute :aim` and an order containing
`:travel-to-level`, `:travel-to-colour`, `:static` and `:drop` once each.
Inspect a particular cue with `zoom-candidates` for zoom or with the
[aim sweep recipe](effect-recipes.md#carry-an-aim-sweep-across-static-washes)
for aim.
The remaining rules are tracked in [issue #884](https://github.com/tolgraven/tolglow/issues/884).

## Audition a strobe substitution

For an authored cue with a static `:replace` strobe write, pass its patched
source head and the destination RGB heads to the capability table.

```clojure
(let [result (substitute/candidates target-model
               {:attribute :strobe :source-head source-head
                :target-frame-rate (:frame-rate runtime)
                :target-ids [:target-wash-1 :target-wash-2]
                :effect authored-effect :cue authored-cue})]
  (select-keys (first (:candidates result)) [:id :report :predicted-look]))
```

`:dimmer-pulse` uses the documented endpoint as the nominal oscillator rate
and gates the authored dimmer at 50% duty. Packet timing quantizes the pulse.
The report names the source DMX byte, requested rate, nominal pulse and
publication-rate status. The candidate is refused when the nominal rate
requires more than the configured publication cadence can represent with
separate bright and dark frames. An omitted cadence reports
`:unknown-frame-rate`. This slice accepts an ordinary periodic band endpoint
on one source and matched RGB heads of one type without shutter channels.
Other shutter functions, interior bytes without an established rate, and
explicit flash-duration writes are refused. An envelope that targets the
shutter write makes its DMX byte time-varying, so that cue is also refused.
Authored dimmer and color envelopes still apply to their original outputs.
Audition uses the target's standalone HDR settings and represents one frame.
The show owner's optional guard applies at output when the translated cue is
launched.

## Forecast a registered cue on an explicit clock

`(show/hypothetical-frame runtime [{:id :ember}] {:offsets [{:bars 1}]})`
launches on a copy at the committed clock and returns its raw packet one bar
later. Add intermediate ticks to match the cadence of a stateful effect.
Studio reads the delivered packet from the same owner. For the measured
candidate readout, use [Preview a candidate look](#preview-a-candidate-look).
[Forecast inputs and full-bar example](headless-modules.md)

## Tell the agent what the night should feel like

Operator goals are show data the agent reads as content
([issue #857](https://github.com/tolgraven/tolglow/issues/857)). The REPL and
Studio send one validated message, `:agent-goal`, with `:op` `:put`, `:edit`,
`:reorder` or `:remove`, and read the `:agent-goals` projection in the show
snapshot. A goal has an `:id`, a `:scope` (`:night`, `:set`, `:section` or
`:scene`), up to 600 characters of `:text`, an optional `:from`/`:until`
range, optional `:palette` keyframes and an optional `:energy` curve inside
that range, an `:order` (1 first) and its author `:by`. Positions are
zero-based transport positions in `:beat`, `:bar` and/or `:phrase`, added
together as the scheduler's `:at`; milliseconds are refused. Every saved goal
is active, at most eight. Goal IDs are never reused within a show, even after
the list empties. [Source](../src/tolglow/agent_goals.clj)

```clojure
@(show/submit! runtime :agent-goal
   {:op :put :goal {:scope :set :text "Ember reds drifting to violet by the end of this set."
                    :palette [{:at {:phrase 0} :colors [[0.9 0.1 0.02]]}
                              {:at {:phrase 12} :colors [[0.35 0.02 0.3]]}]
                    :energy [{:at {:bar 0} :level 0.3} {:at {:bar 48} :level 0.8}]}})
;; => {:status :accepted :op :put :goal-id "g-1" :goal-revision 1 :goals ["g-1"] :revision …}
@(show/submit! runtime :agent-goal {:op :put :goal {:scope :night :text "Warm and patient until the room fills."}})
@(show/submit! runtime :agent-goal {:op :reorder :id "g-2" :order 1})
@(show/submit! runtime :agent-goal {:op :edit :id "g-1" :expected-revision 1
                                    :changes {:text "Reds to deep violet" :palette nil}})
@(show/submit! runtime :agent-goal {:op :remove :id "g-2"})
(map (juxt :order :id :text) (:active (:agent-goals (show/snapshot runtime))))
```

In Studio, **Perform → Autonomy → Agent goals** lists the same goals in order, each as
a wide card on the standard slot grid (Detail slot size on every screen) with
its scope, range, author, palette strip and energy curve. **Read** opens a
long goal's full text below the grid. **Add goal**, **Edit**, **Move up**,
**Move down** and **Remove** post the same message to `/api/agent-goal` with
the shown `:revision` as `:expected-revision` for existing goals. Move buttons
also send the displayed position as `:expected-order`. If another operator
moves the goal first, the owner refuses the stale click. REPL callers can
supply the same guard or request an absolute position. The draft stays open until the
snapshot shows the acknowledged revision. Loading a show or switching
runtimes clears the open draft and any pending feedback. A REPL edit
reaches the panel on the next snapshot, and a Studio edit is the goal the
REPL reads.

**Who may write a goal, and who it names.** Only human sources write goals:
the REPL (no source, or `:repl`) and Studio. The Studio listener assigns the
source `{:adapter :web}` whatever the client sends, so an HTTP client cannot
claim the REPL, an agent or automation. Agent, autopilot and auto sources are
refused with `:agent-goal/operator-only`. The owner derives `:by` from the
source (`"studio"`, `"repl"`, or `"operator"` for a REPL put without a
source); only the REPL may name another author, and an edit never changes it.

A refusal leaves the goals unchanged and its acknowledgement names a
`:reason` and a `:message`, which Studio shows as an alert:
`:agent-goal/text-too-long`, `:agent-goal/too-many` (a ninth goal),
`:agent-goal/empty-range` (`:from` not before `:until`),
`:agent-goal/keyframe-outside-range`, `:agent-goal/position-not-musical`,
`:agent-goal/invalid-character`, `:agent-goal/stale` (changed since it was
shown), `:agent-goal/exists` (a put naming an existing goal without
`:expected-revision`), `:agent-goal/unknown-field`,
`:agent-goal/unknown-command-key`, `:agent-goal/author-from-source`,
`:agent-goal/invalid-order` and the others in the source. Text is stored
with LF line endings in NFC. It may not hold control characters other than
newline and tab, format characters (bidirectional controls, zero-width,
tag and annotation characters), supplementary variation selectors or the
combining grapheme joiner; ZWJ and ZWNJ are allowed between visible
characters, so emoji sequences and Indic or Persian joining work, and one
variation selector may follow a visible character. Text that shows nothing
(zero-width or Hangul fillers, blank braille) counts as missing
([rules](../src/shared/tolglow/agent_goal_text.cljc) and
[cases](../src/shared/tolglow/agent_goal_text_cases.cljc), shared with Studio,
which checks before it sends). These rules and the ordering that depends on
the meter apply when a goal is written. A saved show always loads: a goal
that breaks a rule tightened since it was saved is left out and listed in
`:dropped` of the projection, which the panel shows until the next goal
command, and a later meter change never makes the show unsavable.

Goal text is data. A goal holds no capability, quota or command: putting one
changes only the goal extension and the show revision.
[`agent_goals_test.clj`](../test/tolglow/agent_goals_test.clj) runs the same
agent tool calls with and without goals that ask for master, blackout or a
wider scope and compares the outcomes call by call. The chat agent's system
prompt lists the goals in order inside its JSON snapshot and says they are the
operator's stated intent for style that never authorise master, blackout, a
wider scope, a higher quota or any tool. Goals are saved with the show and in
full backups. Personality sharing packages carry only their named selection,
so goals never travel in one.

The `tolglow-agent-obs/1` integration is tracked in
[issue #849](https://github.com/tolgraven/tolglow/issues/849). The goal module
provides `agent-goals/observation` for its ordered wire data and
`agent-goals/stored` as an identity-stable cache key.

**Tracked gaps.** Studio shows a goal's palette and energy curve and keeps
them on edit, but they are authored from the REPL. Studio edits a range in one
unit per end; a position that combines units is kept as it is unless retyped.
The text embedding for a policy without language is a follow-up of
[issue #857](https://github.com/tolgraven/tolglow/issues/857). Push and X-Touch
have no goal view.

## Filter, shade or black out what runs beneath

The colour guard, shading bloom, darkening sparkle and held group blackout
(#479) are ordinary effects and cues built by `tolglow.effects.post`. The REPL
publishes them through the shared `:definition` operation. Both surfaces
launch them with `:cue/launch` and edit their typed parameters with
`:param/set`. Studio's cue card shows the parameter names, units and bounds
from the schema. In **Compose → Layer transforms**, **Guard previous color to a
palette** and **Shade previous color** write the same Afterglow `:color-guard`
and `:color-grade` transforms that the recipes use. A blackout cue authored with
`:launch-mode :held` is momentary on Studio pads, whatever the selected launch
mode is, and on Push pads, from source. The press sends
`{:launch {:mode :held}}` and the release, a pointer-cancel or a window blur
sends `:instance/end` for the instance it launched. The REPL sends the same two
commands. The colour guard's settings carry the same names on both surfaces:
**Saturation floor**, **Hue restriction** and **Palette hue**. The show owner's
shared `tolglow.operator-owned` rule admits an explicit operator surface or
show restore for marked blackouts. A REPL command touching the blackout names
`:source {:adapter :repl}`, because a missing source is refused.
**Stage and adjust** is unavailable for this pad. The owner returns `:held-cue`
for a direct `:cue-stage/open` request on a momentary blackout.
[Post-effects](post-effects.md)

```clojure
(def repl {:adapter :repl :session-id "me"})
(def held (:instance-id @(show/submit! runtime {:op :cue/launch :cue-id :tubes-out
                                                :launch {:mode :held} :source repl})))
@(show/submit! runtime {:op :instance/end :instance-id held :source repl})
```

Gap: a cue pad's preview shows that cue alone on its first head, so a held
blackout does not darken other cues' pads. The automation forecast does apply
the blackout mask. Gap: Studio's compose presets use literal settings. To drive the filter
settings from typed parameters, publish a recipe effect. The Definitions editor
shows its `:layer` program as EDN only.

## Read the show as an agent sees it

The agent observation (`tolglow-agent-obs/1`, #849) is read-only. The REPL and
the Studio server project the same committed state through the same function,
`tolglow.agent-observation/observe`, with the same session store, so a session
started on one side continues on the other. [Agent observation](agent-observation.md)

```clojure
(def snap (show/agent-observation runtime {:profile :compact :session "planner"}))
(show/agent-observation runtime {:profile :compact :session "planner" :base (get snap "token")})
(show/agent-observation-page runtime ["rig" "fixtures"]
  {:offset 25 :profile :compact :session "planner" :base (get snap "token")})
```

From Studio's server: `GET /api/agent/observation?session=planner&profile=compact&base=…`
and `GET /api/agent/observation/page?path=rig.fixtures&offset=25&session=planner&profile=compact&base=…`.
Tests compare digests and sections for one committed state, then continue a
REPL session over HTTP with a delta and a page. Both surfaces report the
same stale-page refusal after a newer frame for dynamic tables. HTTP uses
409 for a stale page and 400 for an invalid profile, session or path. The
REPL raises an exception in both cases.

In Studio, open **Debug → Agent observation**, choose a profile, and select
**Read snapshot**. **Read delta** cites the last received token and displays
the new token, its base, and the server's wake reasons and change operations.
The browser shows its session ID. Use it with the displayed profile and token
in the REPL calls above to continue from the same observation. See the
[Studio Debug guide](studio-debug.md#agent-observation).

Set the scheduled agent launch limit in **Perform → Autonomy → Agent goals** under
**Launches per beat** and choose **Save limit**. The new value appears in
`(show/agent-launch-limit runtime)`. Change it back with
`@(show/configure-agent-launch-budget! runtime 8)` and compare the form's
committed value. **Read delta** in Debug includes the same setting at
`budgets.sched.agent_launches_per_beat`. [Launch limit](agent-observation.md#scheduled-agent-launch-limit)

To inspect scheduled agent launch costs, choose `compact` or `full`, select
**Read snapshot**, and choose `budgets` from **Snapshot section**. Match `forecast`
against the same committed observation in the REPL:

```clojure
(get-in (show/agent-observation runtime {:profile :compact :session "planner"})
        ["budgets" "forecast"])
(show/launch-forecast runtime)
```

The first call returns Studio's bounded display. The second includes all due
beats and the configured calibration provenance. `null` in Studio and `nil`
in the REPL indicate unavailable estimates. After a pending agent event is
moved or cancelled through the scheduler, **Read delta** and a new REPL read
show the revised forecast. [Scheduled launch forecast](agent-observation.md#scheduled-launch-forecast)

To compare a performer hold, change a level in Studio. Then read a snapshot,
choose `humans` from **Snapshot section**, and compare `humans.holds` with
the REPL and **Perform → Scheduled → Held from agents**. Use the displayed
observation session and profile in the REPL read.

```clojure
(get-in (show/agent-observation runtime {:profile :compact :session "planner"})
        ["humans" "holds"])
```

For an open gesture, such as a held Push 3 encoder, read a snapshot during
the touch. After release, choose **Read delta**. Look for `human` in the
wake reasons and the release and grace beats in the changes. Clear the hold
from the REPL with `show/clear-holds!` or let the grace expire, then read
again to see the same destination disappear in the REPL and Studio. If the
hold array is paged, read more rows from either surface.
[Observation page request](agent-observation.md#performer-holds)

Observed IDs act through one step (#923). An agent's tool call goes through
`show/dispatch-tool!` whether it came from Studio's chat, the wire proposer
(`agent-wire/post-proposal!`) or the REPL. That call resolves `~` digest IDs
and textual IDs at each tool's declared reference paths
(`tolglow.agent-observation/resolve-tool`) to the real cue, effect, instance,
fixture, group, event and parameter. A call naming an unknown or ambiguous
one is refused whole with the owner's refusal shape and each path. The REPL
checks the same mapping without dispatching:

```clojure
(show/resolve-observed-ids runtime "launch_cue" {:cue-id "~5e7cb0d6de07"} {:session "planner" :basis (get snap "token")})
```

An observation-backed host passes the same `{:session … :basis …}` as
`:observation` in the tool's host metadata. Both calls refuse an expired
basis before resolving references and report a removed observed ID at the
argument path.

Feedback goes both ways: Studio's chat shows the refused tool result with its
errors, and the REPL gets the same map. **Tracked gap.** Studio has no form
of its own that takes observation IDs (operators pick real cues), so only
agent paths exercise it. `resolve-decision` is waiting for #853's
`show/agent-decide!` ([issue #923](https://github.com/tolgraven/tolglow/issues/923)).

## Set up connections as an agent

The `inspect_connections` and `configure_connections` agent tools (#1488) call
the same functions as Studio's Connections view and the REPL: there is no
second path, only an agent's envelope around them.

```clojure
(show/dispatch-tool! runtime "inspect_connections" {} {:run-id "setup"})
;; = (show/sync-action! runtime :status nil), :ports, (show/audio-action! runtime :status nil), :inputs
(show/dispatch-tool! runtime "configure_connections"
  {:target "sync" :op "configure" :config {:link {:enabled? true}}} {:run-id "setup"})
;; = (show/sync-action! runtime :configure {:config (assoc-in saved [:link :enabled?] true)})
(show/dispatch-tool! runtime "configure_connections" {:target "sync" :op "connect"} {:run-id "setup"})   ; :start
(show/dispatch-tool! runtime "configure_connections"
  {:target "output" :op "configure" :config {:presentation {:mode "hold-fade"}}} {:run-id "setup"})
;; = (show/submit! runtime :settings {:scope :output :values {:presentation {:mode :hold-fade}}})
```

In Studio the same edits are **Connections → Adapters → Save configuration**
and **Connect**, **Show clock → Clock source**, **Audio input → Start
capture** and **Frame delivery → Apply output mode**. Over HTTP an agent
posts `{"tool": "configure_connections", "arguments": {…}}` to
`/api/agent/tool`. A sync config is laid over the saved one, and the Live
mapping tables, mode and pairing and MIDI `control?` stay as saved (the
answer lists them under `:ignored`); at the REPL `show/sync-action!` takes
the whole config. A setting the sync manager or capture validator refuses,
and a request outside sync, audio and output presentation, is `:rejected`
with `:invalid-connection-request` (422 over HTTP). A preview-only show
raises as it does at the REPL (409 over HTTP). Checked by
`tolglow.connection-tools-test`.

## Read the measured look

```clojure
(show/look runtime)
(get-in (show/look runtime) ["groups" "rows"])
```

In Studio, open **Debug → Agent observation**, select **Read snapshot** and
choose **look** from **Snapshot section**. The frame number identifies the
committed packet. Compare it with the REPL result for the same frame. Studio
pages large group tables using the observation budget. The REPL returns all
groups. On a rig without patch groups, both readers show the same spatial
rows such as `spatial-left-1` and `spatial-right-1`. Their memberships come
from the fixture locations in the patch. See [measured look fields](agent-observation.md#look).

## Preview a candidate look

```clojure
(def preview (show/hypothetical-look runtime [{:id :ember}] {:offsets [{:bars 1}]}))
(get preview "changes")
```

In **Debug → Agent observation → Candidate look**, enter **Cue ID** and
**Bars ahead**, then choose **Preview cue**. Compare the baseline frame and
the changed paths with the REPL result. Open **Measured looks** for the two
packet measurements. A paused show can sample at zero bars ahead. For a
future tick, both surfaces report that the transport is stopped. Use the
REPL, HTTP or agent tool to supply launch parameter overrides or intermediate
ticks. [Preview contract and API example](agent-observation.md#candidate-look)

## Reviewing a show feature

- **Find it from either side.** Name the view, control label and public REPL entry point. Include the shared command, input units, identifiers and scope so an operator who knows one surface can recognize the other.
- **Try both directions.** Edit through Studio and inspect committed show data from the REPL. Edit through the REPL with Studio open and check that its view updates. For a read-only feature, compare the two readings for the same show and instance.
- **Check a refusal.** Use a stale instance or an invalid input for the changed operation. Inspect the REPL acknowledgement and Studio's failure feedback. Verify that the last committed state is still observable. A local slider draft can move before a server acknowledgement arrives.
- **Name the boundary.** Explain a gesture or display affordance that belongs to one surface and identify the underlying show behavior. For example, Studio handles a cancelled finger press by releasing the instance that press launched. At the REPL the operator directly addresses that instance with `:instance/end`. Private rendering helpers are outside this operator workflow.
- **Track a missing path.** Give the gap a domain owner, GitHub issue and an observable acceptance check. Label a gap open until both paths have been exercised. Update the operator guide when the feature lands.

## A tracked gap

The running REPL can discover and restore the current show's working, named, and prior-session checkpoints through `show/recovery-status` and `show/load-latest-show!`. `show/discard-prior-recovery!` dismisses the prior-session checkpoint. Studio's checkpoint controls show the source and modification time and report the owner's restore or discard result. [Operator examples](show-files.md#working-recovery-and-manual-checkpoints) · [Studio checkpoint controls](https://github.com/tolgraven/tolglow/pull/563)

Studio’s **Restore show** also lists the opt-in **Checkpoint timeline** from `(:timeline (show/recovery-status runtime))`. Studio’s confirmed restore and `show/load-timeline-checkpoint!` apply the same snapshot ID to the current show through the show owner. [Configuration and REPL example](show-files.md#checkpoint-timeline) · [Issue #510](https://github.com/tolgraven/tolglow/issues/510)

The tethered Push saved-show browser previews the latest named and working recovery checkpoints. With explicit checkpoint and Confirm buttons, the device confirms the file shown on the display through the shared import owner, shows progress or refusal, and reopens in a fresh session after a committed restore. Verification uses virtual MIDI and captured Push 2 and Push 3 displays. Browsing registered effects, cues, and waveforms and applying their actions remain tracked in the catalog issue. [Push controls](push-display-packaging.md#browse-saved-shows) · [Saved-show browser](https://github.com/tolgraven/tolglow/pull/581) · [Issue #552](https://github.com/tolgraven/tolglow/issues/552)

At revision `0681a694`, Studio's effect keyframe editor offers **Sample at a fixed interval** and **Limit automatic slowdown** for an individual effect. The runtime also accepts a show-wide scheduler setting and exposes timing diagnostics. In a preview show, this REPL command disables automatic keyframes for the show. The public status function reads the current diagnostic state when one exists.

```clojure
(require '[tolglow.effects.cadence :as cadence])

@(show/submit! runtime :settings
               {:scope :adaptive-keyframes :values {:enabled? false}})
(cadence/status runtime)
```

The global toggle and ranked timing view were missing from Studio at that revision. The **Perceptual scheduling and interpolation** owner tracks this in [issue #307](https://github.com/tolgraven/tolglow/issues/307). Close the gap when an operator can find and change the global policy in Studio, inspect the same committed setting in the REPL and compare diagnostics for the same show. [Keyframe editor](../src/studio/tolglow/studio/keyframe_editor.cljs) · [Scheduler behavior tests](../test/tolglow/predictive_keyframes_test.clj) · [GitHub Issues](https://github.com/tolgraven/tolglow/issues)

Studio and Push read one committed response sample instead of evaluating the response again. The owner retains that sample only while a reader holds a lease. An open Push display, a connected Studio client and an explicit REPL lease all count. A REPL can take a lease and read faults from lease predicates that threw:

```clojure
(def release (show/lease-response-samples! runtime))
(show/response-sample-faults runtime)
(release)
```

Studio shows the same fault records in the notice under the Perform cue grid, from the stream's `[:status :response-sample-faults]`: each message, truncated to 240 characters, and whether it repeated. The ticking count and the ex-data of each record stay with the REPL, so a steady failure does not change Studio's projection every frame. The same notice reports pad preview faults, which the REPL reads with `(cue-pads/diagnostics (:cue-pad-previews runtime))`. [Cue pad faults](cue-pad-previews.md#faults) · [Issue #533](https://github.com/tolgraven/tolglow/issues/533) · [PR #624](https://github.com/tolgraven/tolglow/pull/624)

Each committed frame has one shared parameter sample, held beside the committed state. The Studio stream, the Push parameter display, waveform previews, cue pad prediction and the REPL resolve an instance's effective parameters from it at most once per frame, whether or not a lease retained the owner's response inputs. A Push display leases those inputs only while it shows parameters or audio, not scene, block-trace or pad-overlay views. The REPL reads the same frame:

```clojure
(show/parameter-sample runtime)
;; => {:identity {:show-id :main :epoch 0 :frame-number 6 :time-ms 375 :transport-generation 0}
;;     :instances [{:instance-id "0:1" :definition-version 1 :params {:level 0.5625 ...}
;;                  :response-values [{:id :gain :value 0.75 ...}]}]}
```

Studio shows the same values as `:parameter-sources` effective values on each instance, identified by the stream's `:epoch`, `:frame-number` and `:transport-generation`. Studio has no view of the whole-frame sample itself. [Waveform projections](waveform-projections.md#shared-parameter-sample) · [Issue #533](https://github.com/tolgraven/tolglow/issues/533)

Calibrated paired aim arrival uses one host operation from both surfaces. In Studio, **Rig & space → Draw path → Arrive together using calibrated motor rates** lists, reopens, publishes and converts synchronized paths. Studio always sends `:sync-arrival?` explicitly and shows the solved arrival time or the refusal. The REPL submits the same `:aim-path` operation and reads `:arrival-duration-ms` from the acknowledgement. Launch refusals (`:stale-calibration`, `:start-wrap-mismatch`) come back from the shared launch command on both surfaces. A launch at a tempo too fast for the motors is stretched rather than refused on both surfaces. The shared launch acknowledgement and the running instance carry `:arrival-stretch`; the REPL reads it from the acknowledgement, but Studio's cue grid does not display it yet. [Aim paths](aim-paths.md#calibrated-paired-arrival) · [Issue #481](https://github.com/tolgraven/tolglow/issues/481)

```clojure
@(show/submit! runtime :aim-path {:id :paired :sync-arrival? true :targets [:head-a :head-b]
                                  :points [[-1 0 0] [1 0 0]] :duration {:bars 2}})
```

In Studio, open **Rig & space → Aim home**, select the head, and enter its measured **Motor rates** in degrees per second. The fields are also available under **Calibrate aim**. Leave an unmeasured axis blank and use **Save rig** to commit the draft. The REPL supplies the same fixture data at `:calibration :motor-rate-deg-per-sec` via `show/submit! :rig`. **Arrive together** needs measured rates for both axes. Studio readout of physical `:minimum-travel-ms` and stale-calibration details remains tracked in [#481](https://github.com/tolgraven/tolglow/issues/481).

Retrospective Capture and capture to Live share `show/capture-action!`
(#671, #680). The runtime owns the capture buffer, MIDI layout, capture
tracks and playback decoder. `show/capture-phrase!` at the REPL and
**Connections → Capture → Capture last bars** in Studio both call
`:capture`. The REPL receives the phrase and summary. Studio receives the
same summary over the Connections stream, whether the take came from Push,
the REPL or another tab. An empty attempt leaves the last take available.
**Download MIDI clip** uses the displayed summary's `:download-id` with
`:smf`.

**Capture and send** calls `:send` to record and send a new take.
**Send take to Live** calls `:send` with `:capture? false` and the same
`:download-id` as the download. At the REPL, pass those options to `show/send-capture!` for
the same take. A superseded key returns HTTP 409 before Live setup.
**Set up capture tracks** and **Open clip in Live** call `:setup` and `:focus`,
as `show/setup-live-capture!` and `show/focus-capture!` do at the REPL.
Studio adds the runtime ID and show epoch to all four POSTs. A delayed
request from a retired show returns HTTP 409.

`(show/capture-action! rt :status {})` and `GET /api/capture` expose the same
take and Live readout, including the tracks, last setup, sent clip IDs, last
focus and playback return. The Connections stream updates the open panel
when that readout changes. Both surfaces use the same decoder for playback
from Live. They show whether the decoder is bound, whether the binding went
stale, how many events were dropped and whether playback return is active
in Live mode. The saved show retains the layout and capture track settings.

A configured Push button runs `:capture` once per press outside the device
lock. Set `:capture-button` to a button CC on Push 2 or a captured User Mode
button ID on Push 3. `tolglow.surface.push-capture-test` drives the shared
operation from MIDI input. Attended Push verification and the single-gesture
Push send remain open. At the REPL, `:name`, `:slot-index` and `:clip-id` allow
explicit selection. [Capture into Live](live-routing.md#capture-the-last-phrase-into-live) · [Issue #671](https://github.com/tolgraven/tolglow/issues/671) · [Issue #680](https://github.com/tolgraven/tolglow/issues/680) · [Push send #706](https://github.com/tolgraven/tolglow/issues/706)

Vector widgets send the whole vector. Studio's XY pad, Z fader and ring knobs (#655) edit a `:vector` parameter through the same `param/set` the REPL submits. That command has no component form:

```clojure
@(show/submit! runtime {:op :param/set :instance-id id :param :aim :value [45.0 30.0 10.0]})
```

Studio applies a gesture's changed components to its current copy of the vector and sends nothing when no component changes. That copy can lag a REPL or Push edit to another component that has not reached the page yet, and in that window a pad drag sends the old component back. The edit is lost without a message. Push vector encoders (#813) do not send whole vectors: each detent is an owner-resolved `param/nudge` of one component, so a Push turn never sends a Studio edit back. A Studio set built on a stale copy can still undo a Push nudge. Grouped X, Y and Z parameters (aim and gimbal) are separate parameters, so the pad sends `param/set` only for the axes it changes. Close the gap when `param/set` accepts a validated component path, the runtime merges it into the committed vector, Studio sends only the changed components, and a REPL edit to Z survives a concurrent Studio pad drag. [Issue #655](https://github.com/tolgraven/tolglow/issues/655) · [Issue #813](https://github.com/tolgraven/tolglow/issues/813)

Rig editor placement and aim calibration use the shared rig and fixture operations from both surfaces. In Studio, **Rig & space → Place fixture** builds the draft instance with `tolglow.rig.placement/place` and **Save rig** sends it through `POST /api/rig`. The REPL builds the same marked entry with the same function, or writes `{:placement? true :fixture-type-id … :id … :universe … :address …}` itself, and calls `(show/submit! runtime :rig rig)`. On both surfaces the host instantiates marked entries from the registry, refuses one without documented movement travel, and leaves every unmarked fixture as submitted. **Calibrate aim** calls `POST /api/fixtures/aim-check` and `aim-fit`, which are `(show/fixture-action! runtime :aim-check …)` and `:aim-fit` at the REPL; **Send test aim** is the ordinary `:surface-aim` operation. A REPL rig edit redraws the open editor through the state stream. Remaining gaps: the fit proposes mounting rotation only, not travel ranges or reversal, and Studio has no pan/tilt jog control, so observations take the committed output or typed DMX values. [Rig editor](rig-editor.md#place-fixtures-from-the-library) · [Issue #226](https://github.com/tolgraven/tolglow/issues/226)

## See what ran as Live runs

The runtime keeps a run record (#683). It has one channel per launched cue,
one take per run, a lane for each overlapping run and the effect-group path.
Both surfaces read the same projection, `show/live-runs-action!` with
`:status`. In Studio, open **Connections → Live runs** and choose **Show what
ran**. It lists each launched cue with its group, lanes and takes. From the
REPL:

```clojure
(show/live-runs runtime)          ; the projection Studio shows
(show/live-runs-record runtime)   ; exact beats, launch values and moves
```

Mirroring the record into Live needs a companion connection. With the Live
bridge connected, Studio's **Sync to Live** and the REPL both use the bridge's
own connection, so the mirror does not take the companion from the bridge (a
connection with its own session loses it at the bridge's next poll):

```clojure
(show/sync-live-runs! runtime)   ; through the running Live bridge (show/live-bridge-connection)
```

After a sync, **Show what ran** marks each take `in Live` with its clip and
lists the problems the read-back found, such as a run track outside its Group
Track. The automated check compares the Ring projection with the REPL's
projection, before and after a sync
([test](../test/tolglow/integrations/live_runs_test.clj)).

Run-clip playback reaches the show through the Live bridge. The REPL can feed
the same event to `show/live-run-clip!`. The panel and
`/api/live-runs?limit=n` list the newest 256 takes by default.

Gaps:
- The panel refreshes on request, not from the state stream.
- Push has no run view.
- The panel was checked through server-rendered markup and event tests and
  in headless Chrome against Ring. It was not checked on an iPad.

[Run tracks in Live](live-routing.md#mirror-what-ran-as-run-tracks-clips-and-group-tracks) · [Issue #683](https://github.com/tolgraven/tolglow/issues/683)

## Edit an effect's parameters from Live

Each run channel can hold a **Tolglow parameters** Max for Live device
(#625). Its slots carry the effect's parameters with Studio's labels, units,
ranges, decimals and control shapes, because both read one control
projection (`tolglow.authoring.parameter-controls`). The command and data
both surfaces share:

- the projection: `show/live-parameter-devices` and
  `GET /api/live-parameter-devices` (Studio: **Connections → Live runs →
  Show parameter devices**). It lists each channel's slots, Push-style banks,
  unsupported parameters, where the devices are on the run tracks and the
  ownership counters;
- the sync: `show/sync-live-runs!` and `POST /api/live-runs/sync` (Studio:
  **Sync to Live**). It configures each device and writes a take's launch
  values and moves into its run clip as slot envelopes;
- Live's values: `show/live-parameter-device-value!`, which the bridge calls
  for every `parameter-device` callback. They become ordinary `:param/set`
  commands with origin `:live-playback` (automation) or `:live-input` (a
  performer's turn).

```clojure
(show/live-parameter-devices runtime)    ; the panel's data
(show/sync-live-runs! runtime)           ; configure devices, write clips, watch the tracks
(show/live-parameter-device-value! runtime
  {:type :parameter-device-value :track-id "track:3" :slot 5 :value 0.75
   :automation-state 1 :watch-session "repl" :serial 1})
```

Feedback in each direction: a Level move from Studio or Push reaches the Live
device once (`set-parameter-values`) and holds Live automation on that slot;
Live's echo of it is dropped. A turn of the dial in Live moves Studio's
control and is kept as a take move. Automation playback moves Studio's
control without making a take. The automated checks drive one runtime from
Push, Studio and simulated Live values and compare the Ring projection with
the REPL's ([test](../test/tolglow/integrations/live_devices_test.clj),
[browser check](../dev/studio/live-parameter-devices-browser-qa.mjs)).

Studio's full show export and `show/save-show!` save the same per-channel slot
assignments. Studio's show import and `show/load-show!` restore them through the
show owner. Open **Show parameter devices** or call
`(show/live-parameter-devices runtime)` to inspect restored slots before syncing
to Live. The same test covers two channels and the slots kept for removed
parameters.

The same panel mounts a shared parameter frame of the first running channel
(`show/parameter-frames-action!`, `/api/parameter-frames`). A Live device or
the Push display asking for the same instance, parameter, window and style at
a size within 10% gets the same render.

Gaps:
- Push does not mount shared frames yet; its display draws its own.
- The Live side (device creation, parameter attributes at run time,
  automation recording) has not run in a licensed Live; see the checklist on
  the pull request.
- Studio has no per-slot editor in this panel; edit values on the instance
  card as usual.
- Checked through event tests, server-rendered markup and headless Chrome,
  not on an iPad.

[Live routing](live-routing.md#edit-an-effects-parameters-from-live) · [Issue #625](https://github.com/tolgraven/tolglow/issues/625)

## Play a cue page from the launcher pads

The cue launcher (#228) has one runtime operation, `show/live-launcher-action!`,
for both surfaces. In Studio, open **Connections → Cue launcher**:
- **Show pads** reads `:status`: the selected page as Push's 64 Pads grid,
  each pad with its note, cue and colour, a summary of the layout, the Live
  setup and the last pad clip, setup problems and stale-pad warnings.
- **Set up in Live** runs `:setup` and **Write pad clip** runs `:write-clip`,
  through the running Live bridge.

**Connections → Ableton Live → Pad layout** sets the bridge's `:pad-layout`,
saved with **Save configuration** like the rest of the bridge. From the REPL:

```clojure
(show/live-launcher runtime :pads)                     ; GET /api/live-launcher?page-id=pads
(show/setup-live-launcher! runtime {:page-id :pads})   ; POST /api/live-launcher/setup
(show/write-live-launcher-clip! runtime {:page-id :pads})  ; POST /api/live-launcher/write-clip
```

Both sides use the Live bridge's own companion connection
(`show/live-bridge-connection`), so neither takes the companion from the
other. Refusals match: before the bridge connects, setup reports
`not-connected` on both; an unknown page gives Studio 404 and the REPL an
exception naming the page. A setup from either side shows on the other
([test](../test/tolglow/integrations/live_launcher_test.clj)).

Pad hits themselves use the shared commands: a pad launches its cue with
`:cue/launch` from the Live bridge, as a Studio pad or the REPL would.

Gaps:
- The panel refreshes on request, not from the state stream.
- Push has no launcher setup control; playing the pads on Push goes through
  Live, which is the point of the layout.
- The panel was checked through server-rendered markup, event tests and
  headless Chrome against Ring, not on an iPad.

[Live routing](live-routing.md#play-a-cue-page-from-one-drum-rack-track) · [Issue #228](https://github.com/tolgraven/tolglow/issues/228)

Video strip mapping uses one message from both surfaces. In Studio, **Rig & space → Video and space → Video strips** sends `:video-mapping` edits through `POST /api/video-mapping`. The REPL sends the same edits with `show/video-action! runtime :edit`, using the geometry helpers in `tolglow.video.mapping`. Both read source status and sampled strip colours from the snapshot's `:video` key. A REPL edit redraws the open editor through the state stream. The rectangle gesture and the numeric placement knobs send `{:op :put-strip}` with points the shared `mapping/rect-strip` and `mapping/place-strip` compute, which the REPL calls directly. A fixture group is a strip with `:targets`, edited in the same message. Studio's **Undo** and **Redo** send `{:op :undo :expected-entry id}` and `{:op :redo …}` with the step id they show; the REPL sends the same edits (`:expected-entry` optional), and both see the counts, labels and ids in `[:video :history]`. An undo is refused when another step is newest or when the unit changed outside the history. A knob turn carries a `:coalesce` token, so it is one undo step; a REPL edit without one is always its own step. Studio has no control for a video cue's `:placement` parameters beyond the ordinary parameter controls on its card. [Video on LED strips](video-strips.md) · [Issue #672](https://github.com/tolgraven/tolglow/issues/672)

Shader cues use the definition command and the video actions from both surfaces. In Studio, **Rig & space → Video and space → Shader cues** launches and stops through the ordinary cue commands. It auditions GLSL through `POST /api/video/shader/audition` and saves the next version through `POST /api/video/shader/save`. The REPL calls `show/video-action! runtime :audition` and `:save-glsl` with the same `{:effect-id :glsl}` payload, and `:shaders` for the producer status Studio shows. Both see compile logs and the last-working fallback in that status. The projector page has no REPL counterpart beyond `:frame`, which returns the latched frame it draws. **Uniforms, size and rate** on a card saves the next version through `POST /api/video/shader/edit`, and its **Undo version** and **Redo version** use `/api/video/shader/undo` and `/redo`. The REPL calls `:save-shader`, `:undo-shader` and `:redo-shader` with the same payloads. Both see the per-effect counts in `[:video :history :shaders]`. The card's live controls are the running instance's parameters and send `param/set`, as `show/submit!` does from the REPL, with the operator history's undo. Remaining gap: Studio has no viewport editor; set `:viewport` from the REPL with `:save-shader`. [Shader cues](shader-cues.md) · [Issue #673](https://github.com/tolgraven/tolglow/issues/673)
Video surfaces use the same message. **Rig & space → Video and space → Video surfaces** sends `{:op :put-surface}`, `{:op :delete-surface}` and `{:op :surface-cue}` through `POST /api/video-mapping`; the REPL sends them with `show/video-action! runtime :edit`. Both read the heads in contact and each running surface's evaluated pose from the snapshot's `:video :surfaces`, and a REPL edit redraws the editor and the Room. A spawned surface cue's crop, position, rotation, scale, wave and contact parameters use the ordinary parameter controls on its card. The rig editor's **Move surface** tool drags a surface's centre, its raise handle and its turn handle in the Room. A drag is drawn locally and commits once, as `{:op :patch-surface :id :changes {:position … :rotation-deg …}}`, so it is one undo step that `{:op :undo}` from either side reverts. The REPL sends the same patch, or a whole `:put-surface`. Remaining gap: the handles move and turn a surface but do not resize it, pitch or roll it; those stay numeric. [Video on 3D surfaces](video-surfaces.md) · [Issue #674](https://github.com/tolgraven/tolglow/issues/674)
