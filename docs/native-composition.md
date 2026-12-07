# Compound cues and native layers

Place cues in a macro to run them together. Each execution has its own lighting
layer. Slots run in authored order on each head, so one cue can rotate the
color or shift the 3D aim point produced by the previous cue. Afterglow resolves
the completed layer at the priority position of its highest ordered active
member. Independent cues above that position still control the result. Members
of a sequence share the same layer whenever their lifetimes overlap, including
release envelopes. The values a modifier reads are from the current frame.

In Studio, open **Compose**, add two cues and expand **Layer transforms** on the
second slot. Choose **Offset aim point**, enter the displacement in meters and
enable **Include earlier members’ heads** to apply it to heads touched by the
first slot. Lower **Layer opacity** to mix the final color and aim with cues
beneath the compound. **Save & play** starts a fresh execution with the edited
slots. An existing execution retains its slot program until restarted.

## Authoring in Clojure

The following macro turns an existing red wash green by rotating the hue a
third of a turn. Both slots refer to registered cues. The cue in the second slot
may contribute its own values as well. For each target head, the second slot
stores an exact beat fraction and reads it back for the rotation.

```clojure
{:id :turn-the-room :mode :macro :opacity 0.75
 :slots [{:cue-id :red-wash}
         {:cue-id :accent
          :targets :previous
          :transforms [{:attribute :beat-ratio :value 1/3}
                       {:attribute :color
                        :value {:op :rotate-hue
                                :args [{:op :previous :attribute :color :default [0 0 0]}
                                       {:op :field :attribute :beat-ratio}]}}]}]}
```

A registered effect can supply its own layer program. This definition moves
the aim point of earlier members one meter right and half a meter down. It can
be published as an ordinary effect, placed on a cue, and reused in several
compositions. An unpinned running cue using a reload policy that follows
registry changes picks up edits to its effect program.

```clojure
{:id :shift-aim :version 1
 :layer {:targets :previous
         :transforms [{:attribute :aim
                       :value {:op :add
                               :args [{:op :previous :attribute :aim}
                                      [1 -1/2 0]]}}]}}
```

By default, a slot transforms the heads to which its effect contributes.
`:targets :previous` also includes heads touched by earlier layer members.
For an individually launched modifier, set the effect’s ordinary top-level
`:targets` to specific fixture IDs. A standalone modifier with
`:layer {:targets :previous …}` and no explicit fixture IDs follows the heads
that lower-priority lighting has already touched. A modifier with direct
outputs can read those outputs and transform them in the same member.

A registered modifier gets the category tags for its output and transform
destinations. An aim filter that reads dimmer belongs to Movement. A modifier
that writes both an aim and a color also appears in Color. These tags feed
Studio, Push and the shared category selectors that pause or fade effects.

| Expression | Value for this head |
| --- | --- |
| `{:op :previous :attribute :aim}` | Vector as it stood before this member, including lower-priority lighting |
| `{:op :incoming :attribute :color}` | Color contributed by the member’s direct outputs |
| `{:op :field :attribute :color}` | Current value including the member’s earlier transform steps |
| `{:op :add :args [a b]}` | Componentwise sum, including scalar/vector combinations |
| `{:op :multiply :args [a b]}` | Componentwise product |
| `{:op :divide :args [a b]}` | Componentwise division, preserving fractions for integer operands |
| `{:op :rotate-y :args [xyz radians]}` | Vector rotated about the positive Y axis |
| `{:op :rotate-hue :args [color turns]}` | Hue rotated by a fraction of a full turn |
| `{:op :color-guard :args [color [min-saturation restriction center]]}` | Color kept in a palette: hue clamped to an arc, low saturation lifted ([post-effects](post-effects.md)) |
| `{:op :color-grade :args [color [dim desaturate hue]]}` | Color hue-turned, desaturated toward its luminance and dimmed ([post-effects](post-effects.md)) |

Use `:default` on any field reference when a previous value may be absent.
Colors accept normalized RGB triples or portable thi.ng colors. Aim points use
signed XYZ world coordinates in meters. Directions use XYZ vectors.
`:beat-ratio` is a musical value shared within the layer for the current head
and frame. Afterglow converts the resulting physical attributes to DMX after
composition. A scratch beat ratio never consumes a fixture channel.

Steps run in vector order, with the effect program followed by the slot program.
Use `:field` to chain the result of one operation into the next. Member opacity
mixes the changed fields with their prior values. Layer opacity then mixes the
finished compound with the underlying lighting once. Show files save the programs
and restore the identity and order of active members and release tails.

The [64-head compound benchmark](performance/compound-layers.md) compares
individual launches, an opaque macro and a translucent transformed macro.
The [pixel modifier benchmark](performance/pixel-modifiers.md) measures colour
modifiers over 2,048 RGB pixels and checks the typed and general paths against
the same captured ArtDMX output, including a white-only fixture.

## Edit sequence steps from code

`tolglow.composition.sequence-edit` takes and returns ordinary sequence definitions.
Select, mute, copy, duplicate, paste and delete steps by their IDs. Supply a fresh
ID whenever inserting a step. Copying retains the authored duration, cue and
parameters. The clipboard and edited definitions are immutable values.

```clojure
(require '[tolglow.composition.sequence-edit :as edit])

(def chase
  (-> {:id :chase :mode :sequence :slots []}
      (edit/add-step nil {:id :wash :cue-id :red-wash :duration {:bars 1}})
      (edit/add-empty-step :wash :pause)
      (edit/extend-duration :pause {:beats 1/2} {:beats-per-bar 4})
      (edit/duplicate-step :wash :wash-copy)
      (edit/toggle-muted :wash-copy)))
```

Use the existing `:composition` owner operation to save and `:composition-run`
to start the saved program. Empty and muted steps occupy their full duration.
On transition, the preceding sequence step releases its own cue instance through
its configured release envelope. Current-step playback data includes the step
ID, kind, mute state and remaining time. [#554](https://github.com/tolgraven/tolglow/issues/554)

### Edit a running sequence

`:composition-step` edits one step of a saved sequence by its ID. When the
sequence is running, the run takes the same edit without a restart. Push,
Studio (`POST /api/composition/step`) and the REPL send the same command.

```clojure
@(show/submit! runtime :composition-step {:id :chase :op :set-muted :step-id :wash :muted? true})
@(show/submit! runtime :composition-step {:id :chase :op :add-empty :after-id :wash})   ; ack names :step-id
@(show/submit! runtime :composition-step {:id :chase :op :set-duration :step-id :pause :duration {:bars 1}})
@(show/submit! runtime :composition-step {:id :chase :op :delete :step-id :wash-copy})
```

- Muting the playing step releases its cue at the next frame. Unmuting it
  launches the cue for the rest of the step.
- A new duration on the playing step keeps the step's start.
- Cue and parameter changes to the playing step apply on its next visit.
- Deleting the playing step leaves the rest of its window silent. The step that
  followed it in playing order starts on the old boundary.
- A sequence keeps at least one step, and durations stay in its clock domain.
- The run edits the definition it captured at start, so saved but unrestarted
  edits stay out of playback. A step that only the saved sequence or only the
  run has is edited there alone. The ack's `:saved?` and `:live?` say which
  took the edit, and `:live-refusal` says why the run did not.

### Mute steps from Push 3

With `:step-editor`, a Push 3 shows a sequence's steps on its captured pads:

```clojure
(show/connect-device! runtime :push-3
  {:session-id "push" :layout my-capture :expression-mode :poly-aftertouch
   :step-editor {:button :note :mute-button :mute :page-buttons [:page-left :page-right]}})
```

- `:button` turns the overlay on and off. It shows the most recently started
  running sequence, or the one `:sequence-id` names.
- Steps fill the captured pads in reading order, top-left first, one page at a
  time. `:page-buttons` page through them and stop at either end.
- A cue step lights grey, an empty step dim and a muted step red. The step
  playing now pulses.
- Hold `:mute-button` and tap a step to mute or unmute it through
  `:composition-step`. While Mute is held, the pads keep the steps they show.
  A step deleted in Studio meanwhile goes dark, and tapping it does nothing.
- Hold the optional `:copy-button` and tap a step to pick it (it lights white).
  Each further tap pastes a copy of it after the tapped step. Releasing Copy
  without a paste duplicates the picked step right after itself. Copies keep
  the cue, duration and mute, and go through the `:composition-step` `:copy` op. As with
  Mute, the pads keep their steps while Copy is held, and paging waits.
- Hold the optional `:delete-button` and tap a step to delete it through the
  `:composition-step` `:delete` op. The pads keep their steps while Delete is
  held. A sequence keeps its last step: tapping it with Delete held does
  nothing.
- The optional `:duration-encoder` names a captured encoder with no parameter
  binding. Turning it changes the picked step's length by one note value per
  detent, also on a fast turn: 1/4, 1/2, 3/4, 1, 3/2, 2, 3, 4, 6, 8, 12, 16, 24, 32, 48 or 64
  beats. A length between two of these moves to the nearer one in the turn's
  direction. The new length is saved in beats. Bars and phrases count as
  4/4. Sequences that count milliseconds ignore it, and without a picked
  step it does nothing.
- With a cue step picked, the bound parameter encoders edit its parameters,
  left to right in the effect's parameter order, as the display lists them.
  The display shows the new value while you turn. It is saved, on the saved
  sequence and the running copy, through the `:composition-step` `:set-param`
  op when you let go of the encoder (at once on an encoder without touch).
  A playing step takes the value the next time it starts. While the overlay
  is open the encoders never edit the live show.
- A plain tap picks a step, and the display shows it: cue, duration, mute,
  whether it is playing, and its parameter values by name. A second tap clears
  it. The display also names the sequence, its step count and the page.
- While the overlay is on, pads never launch or audition a cue. It cannot be
  combined with `:cue-grid` or `:cue-variation-pads?`, which also own the pads.

The LED bytes follow the unverified Push 2 scheme, like the cue grid
([#545](https://github.com/tolgraven/tolglow/issues/545)), and need a hardware check. Code-authored steps need declared typed
bindings with source provenance validated through the cue publication path before
the overlay exposes those values to performance controls.

### Draft a macro on Push 3

With `:macro-editor`, a Push 3 composes a macro on its pads without playing it
([#546](https://github.com/tolgraven/tolglow/issues/546)):

```clojure
(show/connect-device! runtime :push-3
  {:session-id "push" :layout my-capture :expression-mode :poly-aftertouch
   :macro-editor {:button :session :save-button :record :cancel-button :delete :capture-button :duplicate}})
```

- `:button` opens the draft overlay, and pressing it again closes the overlay
  but keeps the draft.
- A pad adds the cue under it to the draft. Tapping a pad of that cue again
  removes it, and re-adding it puts it last, which is how slots are reordered.
  The page buttons still browse pages. Each pad of a drafted cue lights white,
  and other cue pads light dim.
- `:capture-button` replaces the draft with the running cues and their current
  values, like `:composition-capture`.
- `:save-button` sends `:composition-draft`, which saves the draft as the next
  free `:push-macro-N` ("Push macro N") and launches nothing. A cue deleted
  since it was drafted is left out. A refused save keeps the overlay open.
- `:cancel-button` discards the draft and closes the overlay.
- While the overlay is open and the draft has slots, the Room auditions it as
  the scene draft `push-macro-draft`: the slots launched on a private copy of
  the show, restaged on every change and discarded when the overlay closes or
  the session ends. The Room holds one draft, so a draft Studio staged first
  keeps the Room and the Push preview waits.
- Pads never launch a cue on the live show while the overlay is open. It has the
  same pad limits as the step editor, and it sits above it when both are configured.

- The display lists the draft's slots, one per encoder column, with how many
  captured values each holds. Touching an encoder shows that slot's parameter
  values by name. While the overlay is open, the encoders edit nothing.

The display lists the first eight slots; a longer draft shows how many more it
holds. The LEDs and the display need the same hardware check as the step editor.

## Planned blackout and master-scale steps

The available leases cover held web cues, automatic fog pump deadlines, and
photometry sessions. Each admits a different operation and uses a different
clock. In the surveyed show owner, `begin-presentation!` captures the independent
publisher's immediate darkness gate before `composition/advance`. Moving that
gate into composition would still apply a future render target's darkness as
soon as the producer starts. Render targets can lead the physical slot, and
buffered interpolation can still hold older completions. The publisher's
safety hook checks source expiry after selecting and interpolating a packet.
Timed composition overrides need an output control boundary that the publisher
can admit at a physical slot. [Tolglow frame owner](../src/tolglow/show.clj#L1080) · [Publisher gate](https://github.com/tolgraven/afterglow/blob/7a54b5d548ea5b6935d5683a9b412bc5376b3952/src/afterglow/output/scheduler.clj#L43-L71) · [Publisher safety hook](https://github.com/tolgraven/afterglow/blob/7a54b5d548ea5b6935d5683a9b412bc5376b3952/src/afterglow/output/scheduler.clj#L177-L192)

1. Add timed sequence step kinds `:blackout` and `:master-scale`. The latter
   carries a finite `:scale` in `[0,1]`. Use the existing sequence clock and mute
   flag. Identify each acquired override by show epoch, execution owner and
   step visit, with the step ID as provenance. Step end and truncation remove
   exactly that execution's overrides. Replacement runs and loop visits receive
   fresh identities. Repeated ticks and stale releases leave current leases in
   place. Steps skipped in an admitted seek produce no retrospective override.
2. Keep the owner-committed `:master` and `:blackout?` as operator settings.
   Derive effective blackout from operator and pause blackout plus active
   blackout leases. Combine overlapping scale factors multiplicatively in a
   deterministic order. Apply each factor once alongside the capacity ceiling.
   A `0.5` lease over master `0.8` yields `0.4`. If the operator changes master
   to `0.3` during that visit, it yields `0.15`, then returns to `0.3` on release.
   A release affects its lease key alone, so it cannot clear a newer operator
   blackout or change another run's attenuation. [Operator commands](https://github.com/tolgraven/afterglow/blob/7a54b5d548ea5b6935d5683a9b412bc5376b3952/src/afterglow/control/model.clj#L328-L334)
3. Commit sequence advancement and output control before the affected slot's
   effect work, preserving manual command ingress and sensor/subscriber order.
   The control commit survives a later render failure. Admit a bounded boundary
   record with the epoch, patch/control generation and physical target deadline
   from that commit. Present it only when the slot becomes due. Tag each completion
   with the same control generation. Once the boundary is due, the publisher
   should reject older incompatible packets, interpolate only within a matching
   control segment, and use the patch's safe idle packet while waiting for an
   eligible completion. Retain the immediate operator blackout and shutdown
   gates. The publisher consumes owner-prepared boundary data with its existing
   monotonic clock. [Presentation timing](output-presentation.md) · [Buffered sample selection](https://github.com/tolgraven/afterglow/blob/7a54b5d548ea5b6935d5683a9b412bc5376b3952/src/afterglow/render/presentation.clj#L255-L287)
4. Supply the same effective controls to the batch and scalar render options,
   response ceilings and hard-off checks, capacity/autopilot, fog demand, and the
   error fallback. Use the existing linear emission and fixture packing path
   for scale. Fence calibration receipts during an incompatible override.
   Compute the fields for the render context while preserving the operator
   settings in the model and snapshots. Reconcile these changes with #553's
   group attenuation before editing the shared frame owner. On restore, discard
   the pre-restore publisher boundaries and derive new ones from the restored
   run's state under the new epoch. Resume presentation with a fresh compatible
   frame. [Output response](output-response.md) · [Shared renderer entry](../src/tolglow/show.clj#L1282)

Use an injected clock and capture sink to exercise entry, exit, overlap, mute,
pause, catch-up, truncation, replacement, and restore. Change the manual master
and blackout while overrides are active and check both committed settings and
packet bytes after release. Test a renderer that runs ahead of the affected
slot and a completion that misses it under direct, hold/fade, and buffered
policies. Record the nominal slot and actual sink entry. The decisive packet
checks are no early darkening, no older brighter packet after an admitted
attenuation boundary, and no premature brightening on release. Use the existing
fixture patch and real scheduler with capture-only output.
