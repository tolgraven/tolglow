# Browse cue pages on Push

Press **Session** on Push 2. Each miniature shows the arrangement of cues across a page. The outlined miniature is the page mapped to the pads. The eight buttons above the display select the corresponding page. Left and Right browse banks of eight. Selecting a page resets the pad origin. A pad already held retains ownership of its original cue until release.

**Shift + Session** cycles between authored cue colors, effect types and tags, and both together. In the combined view the diagonal divides the two palettes. Pages larger than 8×8 are sampled into an 8×8 miniature. Each occupied bucket uses its first occupied coordinate in sorted order. An empty bucket stays dark. Thumbnails read authored definitions and their pinned effect revisions, so browsing them does not evaluate inactive effects.

Configure the start view under `[:settings :controllers :push-display]` in the show. Use `:mode :pages`, `:page-colors :both` (or `:cue`, `:type`) and optionally `:tag-colors {:custom-tag "#d499c4"}`. Push 3 profiles can map captured controls to the same semantic actions. The offscreen Chromium worker feeds both Wayang on Push 2 and the [tethered Push 3 USB sink](push-display-packaging.md#tethered-push-3). The on-device trial checks screen ownership and physical output.

[960×160 capture](https://raw.githubusercontent.com/tolgraven/tolglow/c7f1a2de26d7105b0a9f7b69ec19abc966ce8e3a/pages/pages.png) · [Watch the page and palette changes](https://raw.githubusercontent.com/tolgraven/tolglow/c7f1a2de26d7105b0a9f7b69ec19abc966ce8e3a/pages/select-and-browse.gif)

## Show one kind of effect

On Push 2, hold **Shift** and press an upper display button to page through
one category of running effects
([#471](https://github.com/tolgraven/tolglow/issues/471)):

| Button | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 |
|---|---|---|---|---|---|---|---|---|
| Shows | All | Color | Intensity | Movement | Beam shape | Strobe | Atmosphere | Modulation |

Page Left and Right then move only through launches whose effect writes that
category, and the encoders edit one of them. When the selected launch falls
outside the filter, the latest launch inside it is selected. Press the same
button again, or button 1, to show every launch. The display names the filter
beside the effect counter. The buttons don't light for the filter yet, and
the mapping needs a hardware check.

## Cue variations

Connect Push 2 with `:cue-variations? true` to use the overlay for the
selected running cue. Press **Note** to cycle through full states, parameter
rows, [knob looks](linked-knobs.md#knob-looks), [recent states](#recent-states)
and the regular pads. With no
cue selected, **Note** opens knob looks directly. The generated pads are amber. Parameter rows follow
the authored parameter order and Page Left and Right move through extra rows.
Press a generated pad to apply its prospective authored state to the selected
instance in one command.

The bottom row holds eight saved states in append order. Blue pads recall a
state. Hold **Record** and press **Note** to append current parameters, or hold
**Record** and press an occupied bottom-row pad to overwrite that slot. Once
all slots are full, append removes the oldest entry and shifts the others left.
Incompatible states appear pink after a schema change and can be overwritten.
The bank is part of the show file.

### Recent states

Every finished human edit of a running cue auto-saves the cue's whole authored
parameter state (#1436). A finished edit is a released Push or X-Touch
encoder gesture, a vector edit, or a run of Studio writes on one cue without
a gap longer than 1.5 s. Each cue keeps its last eight states, newest first, as
`:recent` next to the saved bank. A state equal to the defaults, or one that
is already in the ring (which moves it to the front), never takes a second
slot. Only edits that change the cue count: touching an encoder without
turning it saves nothing. Agent, automation, sensor and REPL writes never
auto-save. Restoring a state is not an edit, so the slots keep their order.
Instances of the same cue share its ring. The ring is part of the show file.

On Push, **Note** after the knob looks opens the recent states. Each pad
column is one cue, named over it on the display with its colour. Its states
run up the column, newest at the bottom, lit in the colour each one restores
(the cue's first colour parameter, else its swatch) and darker with age.
Press a pad to restore that state; hold **Record** and press it to append
it to the saved bank. A stopped cue's column is dim, and pressing one of its
pads launches the cue with that state in one command. Page Left and Right
(or `:variation/previous-page`/`:variation/next-page`) move eight cues at a
time, so twelve cues take two pages. Pink pads no longer fit the cue.

In Studio, a running cue's **Detail → Cue variations** shows the same ring
as **Recent edits**: each slot is marked with the colour it restores, a press
restores it, and the pin keeps it in the saved states.

`(show/cue-recent-states runtime)` lists running cues first, then other cues
that have states. Each slot carries a `:digest`. Submit
`{:op :cue-variation/recall-recent :instance-id id :slot n :digest d}` to
write that state in one command, or `:cue-variation/pin-recent` to append it
to the saved bank. The digest names the state and the slot is only a hint.
A state that has left the ring, or no longer fits the cue, is refused as
`:stale-variation`. Running cue variation previews also return
the selected cue's `:recent` slots.

**Scales** toggles Preferred and Free beat ratios while the overlay is open.
Preferred uses the integer components 1, 2, 3, 4, 6 and 8. Free permits other
exact ratios inside the authored bounds and component limits. The encoder and
touch strip step through exact ratios for bounded beat-ratio parameters,
independent of Shift fine tuning. Studio's **Cue variations** panel under a
running cue's Detail controls also accepts numerator and denominator directly.

### Push 3 User Mode

For encoders alone, set `:cue-variations? true` on the connection and bind a
captured encoder to the beat-ratio parameter. Hold Accent before touching
the encoder to try a ratio and restore its previous value when you lift.

With a [tethered Push 3 display](push-display-packaging.md#tethered-push-3), use
Poly or Mono Aftertouch and add `:cue-variation-pads? true` to the connection
options. Set `:presentation-receipts? true` in the browser display options.
Map the following actions under `:button-bindings` to the IDs of dedicated
buttons in your captured `:layout`.

| Action | Control |
| --- | --- |
| `:variation/cycle` | Cycle full states, parameter rows, [knob looks](linked-knobs.md#knob-looks), recent states and regular cues. |
| `:variation/record` | Hold while pressing Cycle to append, or while pressing a saved pad (cue state or knob look) to overwrite. |
| `:variation/ratio-mode` | Toggle Preferred and Free. |
| `:variation/previous-page`, `:variation/next-page` | Move through extra parameter rows, or eight cues at a time in recent states. |

The screen marks the captured pad positions and distinguishes generated
choices from saved states. Choose a pad once the corresponding frame arrives.
A cue pad held before entering the overlay keeps its release binding. This
route was exercised with injected MIDI and USB transfers.

With those options, touch an encoder bound to the selected cue's beat-ratio
parameter while the cue grid is open. If the parameter has an attached LFO
and Period is available, hold the encoder and press Period to edit the LFO.
For a regular beat ratio, the chooser names the cue captured at
touch and shows exact ratios in the top two captured pad rows. Preferred keeps
the common grid positions. Free fills available pads with additional exact
ratios and includes the current exact ratio when there is room. Both modes
honor the parameter bounds and ratio component limits. Tap a shown pad to choose it.
Several changes from the pads or turns of that encoder share one Undo step
when you lift. Lifting returns to the cue grid. Accent-touch retains its
temporary audition behavior, and a second encoder keeps its own control.
Push 2 uses the ratio encoder and Cue variations controls above. In touch
Studio, open the running cue's **Detail → Cue variations** and enter the
numerator and denominator.

Touch an encoder bound to a color or gradient on the selected running cue
to open its swatches. The columns vary hue and the rows vary lightness. The
bottom row gives neutral shades from black to white when the schema allows
the full range. Tap a swatch after the palette appears. A color uses the last
choice. For a gradient, the first tap starts a new ramp and each distinct pad
adds a stop in press order. The screen numbers the stops and shows the draft.
One stop gives a solid color. Multiple stops are spaced evenly across the ramp.

Lift the encoder to apply the draft as one Studio Undo step and return to the
cue grid. Pads that were held through the transition must lift before they can
trigger cues again. The palette uses fixed swatches in Poly and Mono
Aftertouch. The screen shows the swatch colors. Pad LED messages use the closest
color in the connection's `:pad-leds :palette`.

In MPE User Mode, use the captured `:zone`, `:mpe-note-cells` and fixed encoder
and button addresses for that mode. The palette uses MPE Glide (per-note pitch
bend) for fine hue and Slide (CC74) for HSL lightness. Each finger controls its
picked stop until that pad lifts. Touch the same stop again to continue from its
draft color. In MPE mode, palette LEDs require the separate captured
`:layout :pads` map. [Ableton Push 3 manual](https://www.ableton.com/en/push/manual/) ·
[MIDI Polyphonic Expression](https://midi.org/midi-ci-profile-for-midi-polyphonic-expression)

The software replay uses synthetic MIDI. Device motion direction, actual
channel and note addresses, LEDs and on-device display verification remain
tracked in [#529](https://github.com/tolgraven/tolglow/issues/529).

```clojure
(let [options {:instance-id instance-id :layout :full :seed 0}
      preview (show/cue-variation-preview runtime options)
      selection (select-keys preview [:basis :layout :seed :row-page :instance-id])]
  (show/submit! runtime (assoc selection :op :cue-variation/apply :position [0 1])))

(show/submit! runtime {:op :cue-variation/ratio-set :instance-id instance-id
                       :param :period :numerator 4 :denominator 3})
```

The REPL, Studio and Push use the same cue projection and commands. A projection
becomes stale when its instance, authored parameters or saved bank changes.
Refresh the preview before applying a stale selection. This workflow was
developed against the Push 2 source-derived protocol.

## Spread a cue as you launch it

On Push 3, **Fixed Length** (CC 90) turns on spread mode (#1433). A tap
turns it on or off; held longer than 300 ms it stays on only while held.
While it is on, launch a cue from its pad as usual: once the launch is
accepted, the pads show that launch. Push rows count from the bottom:

- Rows 7 to 3 and row 0 hold one parameter each, in the effect's parameter
  order, six per page. Page Left and Right page them. Pad x sets a number to
  x/7 of its bounds, an enum or a boolean to bin x, and a colour to hue x/8.
  Each press is one `:param/set`, so Undo takes it back. Unbounded numbers,
  vectors, ranges and gradients are left out.
- Row 2 sets how long the launch runs from now: 1, 2, 4, 6, 8, 12, 16 or 32
  bars, or beats while Shift is held. Pressing the lit pad again clears it
  and the launch runs on.
- Row 1 is the launch's step pattern: eight steps, each an eighth note
  unless a period button (the note values printed on the right, when the
  session has `:period-buttons`) picks another length while the overlay is
  open. A lit pad plays that step, a dark one mutes it through opacity, and
  the white pad is the step playing now. Steps run on the beat grid, so
  they line up with bars. Lighting every step again removes the gate. A
  shorter authored pattern shows repeated across the eight pads, and a
  longer one shows its first eight steps. While the overlay is open the
  period buttons set the step length, not a touched LFO's period.

The display names the cue and each row's parameter and value, with ticks
that mirror the lit pads. The pad that launched the cue keeps its release,
so held cues still end when let go. The overlay closes when spread mode
ends, when the launch stops, or when another overlay or mode takes the pads.
The cue keeps running as set. `:spread-mode {:button id :page-buttons [prev
next]}` on the connection picks other buttons, and `:spread-mode false`
turns the default off.

The run length is a show command any adapter can send:
`{:op :instance/set-duration :instance-id id :duration {:bars 6}}` releases
the launch six bars from now, on its own clock and meter; `:duration nil`
clears it. Beats, bars and phrases are accepted.

The step pattern is Afterglow's step gate:
`{:op :instance/steps-set :instance-id id :steps {:pattern [true false true true] :step {:beats 1/2}}}`
mutes the launch on the dark steps, `:steps nil` removes it, and a cue or
launch can carry `:system {:steps ...}` from the start.

Studio has the same two controls in a running cue's detail (expand the
card): the **Run** row's Bars ladder sets the run length (Open clears it)
and its eight steps toggle the gate, with the step length beside them.
Both Push and Studio edit through `tolglow.surface.step-gate`.

## Edit a running LFO period

Hold the encoder for a numeric parameter with an attached LFO. Press its
session’s **Period** button to show the beats × cycles matrix. The top row
divides by 1/4 and the bottom row divides by 8. Tap a lit pad to stage a
value. After the display shows the staged value, press **Period** again to
apply. Lift the encoder before Apply to discard the draft. For example,
the 1 beat column and 3 cycles row give an exact 1/3 beat. The effect keeps the
waveform and its other settings.

On both profiles, a pulse with editable shape offers **Width** or **Slope**
alongside **Cycles**. The display names the next axis. With no staged pad,
press **Period** to switch to that axis. In **Width** or **Slope**, a pad
pairs the column’s period in beats with the row’s percentage. Tap another
lit pad after the staged value appears to replace the draft. Press
**Period** to apply the pair together, or lift the encoder to cancel. The
**Cycles** axis continues to change just the period.

Push 2 uses **Fixed Length** (CC 90) when free, with `:native-display? true`
or an explicit display transport. Push 3 uses a free captured `:right`
button in a Poly or Mono Aftertouch layout with a display that reports
presentation. Bind the track encoder and its touch address to the parameter.
The matrix preserves the original positions of pads on a partial capture.

Set `:period-button` to another free button CC on Push 2 or captured
button ID on Push 3. Set it to `false` to disable Period. An occupied
default stays with its current control. An explicit conflicting assignment
is refused before opening the port.

### Jump straight to a note value

Period buttons set the touched LFO's period in one press, through the same
command as Apply. While you touch the track encoder of an LFO-driven
parameter, the buttons light dim, and the one matching the current period
lights full. Without a touched LFO they stay dark and do nothing.

On Push 2, use the eight scene buttons with the note values printed on them:

```clojure
(require '[tolglow.surface.push-2 :as push-2])
(show/connect-device! runtime :push-2 {:period-buttons push-2/scene-period-buttons})
```

`scene-period-buttons` maps CC 36 (1/4) to CC 43 (1/32t) to beats per cycle;
a quarter note is one beat and a triplet is two thirds of its straight value.
Any other map of free button CCs to exact beats also works. On Push 3, map
captured button IDs to beats with `push-3/note-value-beats`, for example
`{:quarter (push-3/note-value-beats "1/4")}`. A button another control
already uses is refused before the port opens. Both profiles still need
a hardware check of the LED colours.

Use the connected device to read the latest Apply receipt from the REPL.
`period-receipt` returns immediately, including when the show owner is
still processing the edit.

```clojure
(require '[tolglow.surface.push :as push])
(push/period-receipt device)
```
