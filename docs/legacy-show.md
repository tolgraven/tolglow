# Legacy Afterglow show

Joen's own show from the original Afterglow-based Tolglow (2018–2020), imported
as native cues on the [2023 gig rig](gig-2023-venue.md).
[#1483](https://github.com/tolgraven/tolglow/issues/1483) tracks the import;
pages land in slices, and this page lists what each slice brought.

[Source](../src/tolglow/legacy_show.clj) ·
[Main dimmer](../src/tolglow/legacy_show/dimmer.clj) ·
[Movement and pointing](../src/tolglow/legacy_show/movement.clj) ·
[Effects](../src/tolglow/legacy_show/effects.clj) ·
[Effects 2](../src/tolglow/legacy_show/chases.clj) ·
[Colour and modulator](../src/tolglow/legacy_show/color_page.clj) ·
[Channels](../src/tolglow/legacy_show/channels.clj) ·
[Test](../test/tolglow/legacy_show_test.clj) ·
[Effects test](../test/tolglow/legacy_show_effects_test.clj) ·
[Effects 2 test](../test/tolglow/legacy_show_chases_test.clj) ·
[Dimmer test](../test/tolglow/legacy_show_dimmer_test.clj) ·
[Colour test](../test/tolglow/legacy_show_colors_test.clj)

## Run it

```
lein run --config tolglow.legacy-show/config
```

This starts a preview show at 124 BPM with Studio on 127.0.0.1:8500 and no
physical output. From a REPL:

```clojure
(require '[tolglow.legacy-show :as legacy] '[tolglow.show :as show])
(def runtime (show/start! {:model (legacy/model)}))
(show/submit! runtime {:op :cue/launch :cue-id :gather-orbit
                       :source {:adapter :repl :session-id "me"}})
(show/stop! runtime)
```

`legacy/cells` lists every legacy pad with its cue ID, or the reason it was
skipped, and the legacy source it restates.

## How the import works

The legacy grid was built at startup by `tolglow.page` from the page list in
`tolglow.config/pages`, using the builders in `tolglow.cue`, `tolglow.fx` and
`tolglow.param`. That code is still in `src/tolglow/` as reference. Nothing in
the import runs it: each builder family is restated as a portable effect
(`tolglow.effects` IR), so cues edit, save, preview and replay like any other.

- **Pages.** Each legacy 8×8 page is one Tolglow page, and each cue sits on its
  legacy pad. Legacy rows count from the bottom (the Push's pad order), Tolglow
  rows from the top, so legacy `[x y]` is Tolglow `[x (- 7 y)]`. A page with no
  cue on the gig rig (the pixTol channel page) is left out of the model; its
  pads still appear in `cells` with their skip reasons.
- **Parameters.** Cue variables keep their names, defaults and ranges. A
  `beats`/`cycles` pair (or `bars`/`cycles`) sets an oscillator's period;
  turning it changes the speed from the phase already reached. DMX levels
  (`level-dmx`, 0–255) become unit levels.
- **Randomness.** Legacy random draws (`param/rng`, circle positions) hash the
  step count and a `:seed` parameter, so a seed replays exactly.
- **Coordinates.** Aim parameters take legacy coordinates. Legacy Z was
  measured from the main truss; the rig centres the room, so the import adds
  the gig's stage shift (−2 m).
- **Fixtures.** Legacy names resolve on the gig rig, which kept the legacy
  group names and patch order. `:moving-3`, `:moving-4`, the pixTol strips,
  the tube and the COB par were never patched at the gig; cues only for them are
  skipped with that reason. The gig's second wash row answers only to
  all-fixture cues.
- **Pan and tilt.** Raw pan/tilt cues (`pan-tilt-effect` in the legacy code)
  send degrees from each head's calibrated home through its Afterglow
  `[centre half-circle]` calibration. Direction cues use Afterglow's
  convention (`vector-from-pan-tilt`): pan 0, tilt 0 faces the audience,
  positive pan turns toward +X and positive tilt lowers the beam.
- **Priorities.** Each cue keeps its legacy priority, 0 where the legacy cue
  set none, so Moving Circles (4) and Crossover (5) still take over from the
  other movement cues, and pointing (20) and pointing LFOs (30) sit above them.
- **Colours.** Named colours are the X11 colours the legacy pages named,
  with saturation capped at 0.75 as `tolglow.color/create` did, so no
  imported light is fully saturated. Pad swatches keep the uncapped X11
  colour. Hue turns (`color/h`) are in radians, as thi.ng's `rotate-hue`
  took them.
- **Chases.** Step chases start on their first step at launch and crossfade
  over `:fade-fraction` centred on each step boundary, as Afterglow's step
  params did. Oscillators stay locked to the transport.

## Main dimmer pages

Legacy pages `[0 0]` and `[1 0]`, both built by `tolglow.page/main-dimmer`.
Page `[0 0]` has a column per group: all fixtures, then `:moving`,
`:moving-mini`, `:wash`, `:cob`, `:strip` and `:tube`. Page `[1 0]` has a
column per main fixture unit: `:moving-1` to `-4`, then `:moving-mini-1` to
`-4`. Cue IDs on page `[1 0]` end in `-units`. The `:cob`, `:strip`, `:tube`,
`:moving-3` and `:moving-4` columns are skipped because the gig never patched
those fixtures.

| Pad | Cue | Legacy source |
| --- | --- | --- |
| x, 0 | `dimmer-strobe-<group>` *Group* Strobe, held, priority 11000 | tolglow.cue/strobe, :velocity-target :level |
| 7, 0 | skipped: the strobe-colour pad (see below) | tolglow.page/main-dimmer :strobe-color cue |
| x, 1 | `dimmer-held-<group>` *Group* Held, held | tolglow.cue/param-page "held" dimmer-effect |
| x, 2 | `dimmer-level-<group>` *Group* Level | "level" |
| x, 3 | `dimmer-random-<group>` *Group* Random | "random" |
| x, 4 | `dimmer-sawtooth-<group>` *Group* Sawtooth | "sawtooth" |
| x, 5 | `dimmer-triangle-<group>` *Group* Triangle | "triangle" |
| x, 6 | `dimmer-sine-<group>` *Group* Sine | "sine" |
| x, 7 | `dimmer-square-<group>` *Group* Square | "square" |
| 7, 1–7 | `dimmer-<type>-all-2` (page `[1 0]`: `dimmer-<type>-all-units`) | tolglow.cue/param-column nil |

`<group>` is `all` for the all-fixture column, otherwise the legacy name.
The oscillator pads have priority 10 and keep the colours of
`tolglow.param/types`.

- **Strobes.** Full dimmers, a grey of `:lightness` (0.9), and each fixture's
  own strobe channel set to `:level` percent of its strobe range, as
  Afterglow's `function-effect` scaled it. On the 60 W beam that range is in
  the shutter channel. Pad velocity sets `:level` at launch and pad pressure
  moves it while held: the parameter carries `:velocity true` for the Push 2
  pad path and `:control/axis [:strike :pressure]` for expressive mappings.
  Launched without a velocity, `:level` is 100.
- **Dimmer oscillators.** Each keeps its legacy variables: `beats`/`cycles`,
  `min`/`max` (legacy DMX, here unit levels), `phase`, `gain`/`offset` on the
  sawtooth, triangle and sine, `down` on the sawtooth (1 falls, 0 rises),
  `width` on the square (on for 1/`width` of a cycle), `min-change` and
  `fade-fraction` on random, and `alpha` on all of them. The level is
  `offset × max + gain × value`, clamped to `min`..`max`, as
  `param/auto-vm-dev` computed it, then times `alpha`. The clamp is
  `tolglow.util/clamp`'s: with `min` above `max` it gives `max` for values at
  or above it and `min` otherwise, rather than faulting. Oscillators stay
  locked to the transport. Random draws a hashed value (`:seed`) per step from
  launch and eases to the next with Afterglow's sine fade curve.
- **Held and level.** The held row's `level` follows pad velocity (full when
  launched without one) and the pad is momentary, as the legacy velocity
  variable made it. The level row starts at the legacy 200 of 255.
- **HTP.** Dimmer outputs blend by maximum, so a dimmer cue never pulls a
  brighter cue beneath it down, as Afterglow's HTP `dimmer-effect` did.

Differences from the legacy cues:

- The legacy strobe's colour parameter passed the colour under `:color`
  where `tolglow.param/color` reads `:base-color`, so the light was always a
  neutral grey of `:lightness`, and the shared `:strobe-color` show variable
  only tinted the strobe pads. The import keeps the grey. Pad `[7 0]`, a blank
  cue whose colour knob edited `:strobe-color`, is skipped: cue `:variables`
  set fixed values rather than a knob, and nothing here reads `:strobe-color`.
- `main-dimmer` put an override `cue/dimmer` (priority 11000) on `[7 1]`, then
  `param-column` replaced it on the same pad, so it never reached the grid.
  `param-column` also passed `:args [:priority 11000]` in a form `cue/auto`
  did not read, so column 7 ran at priority 10 like the other columns. The
  import does the same.
- Page `[1 0]` was configured with `:globals false`, but `main-dimmer` reads
  `:globals?`, so the all-fixture column still took column 7 there, replacing
  `:moving-mini-4`'s dimmer pads; the strobe-colour pad replaced its strobe.
  The import reproduces the page as it was. `:moving-mini-4` has no pad on
  either page, but the all-fixture and `:moving-mini` columns reach it.
- `min-change` compared an absolute DMX difference against 0.15, so it never
  constrained a draw; it is kept as a parameter and still has no effect.
  `phase` now also offsets random steps; legacy random ignored it.
- `cue/auto` wrapped each dimmer in a 600 ms fade in and 1000 ms fade out.
  The gig's output response (150 ms and 200 ms) plays that role here, as for
  every imported cue.
- The global `:lfo-metro-mul`/`:lfo-metro-div` rate multipliers, the
  `:strobe-dimmers` show variable (always 255 here) and the oscillators' pad
  colour animation are not carried over.
- Not a difference: legacy effect keys carry over as cue `:effect-key`, so
  launching a pad ends the running pad with the same key, as before. Each strobe has its own (`:strobe`,
  `:moving-strobe`, …). A column's seven oscillator rows share one key,
  `<group>-dimmer-effect` (legacy `cue/auto` keyed by the printed
  `dimmer-effect` function), and every all-fixture oscillator pad on both
  pages shares `:dimmer-effect`.

## Movement page

Legacy page `[4 1]`. Pads are legacy `[x y]`.

| Pad | Cue | Legacy source |
| --- | --- | --- |
| 3, 5 | `crossover` Crossover | tolglow.fx/crossover-chase |
| 3, 4 | `circle-chain` Moving Circles | tolglow.fx/circle-chain, ceiling |
| 3, 3 | `can-can` Can-can | tolglow.fx/can-can, :move-all cue |
| 4, 3 | `can-can-2` Can-can 2 | tolglow.fx/can-can, second :move-all cue |
| 0, 2 | `sweep-random-moving-mini` Sweep (random) | tolglow.cue/sweep-column :moving-mini, "random" |
| 1, 2 | `moving-cross` Moving Cross | tolglow.page/movement :moving-dimmers chase |
| 3, 2 | `twirl` Twirl | tolglow.fx/twirl via :movement cue |
| 0, 1 | `sweep-triangle-moving-mini` Sweep (triangle) | tolglow.cue/sweep-column :moving-mini, "triangle" |
| 3, 1 | `aim-fan` Aim fan | tolglow.fx/aim-fan via :movement cue |
| 4, 1 | `can-can-pan-tilt` P/T Can Can | tolglow.page/movement inline pan/tilt can-can |
| 5, 1 | skipped: The native runtime has no movement-speed attribute yet. | afterglow function-cue :moving-speed :movement-speed |
| 0, 0 | `sweep-saw-moving-mini` Sweep (saw) | tolglow.cue/sweep-column :moving-mini, "sawtooth" |
| 4, 0 | `can-can-direction` Can Can | tolglow.page/movement inline direction can-can |
| 7, 0 | `gather-orbit` Gather & orbit | new (Joen, 2026-12-08): spread, join, orbit each other, spread |

Differences from the legacy cues:

- `can-can`: the legacy `:spread` variable was never wired to a per-head
  offset, so it did nothing. Here it adds that many degrees of pan per place
  from the centre of the legacy moving list.
- Sweeps: the legacy pads showed width, level and fade knobs, but
  `tolfx/sweep` never read them and ran width 0.1, full level and fade on.
  Those are the defaults here, and the knobs work.
- `crossover`: legacy heads not yet taken over, and every head on the final
  blank step, kept whatever the cues beneath were doing. Native effects cannot
  pass a head through yet, so a head not yet taken stays dark, aimed at the
  floor 1.5 m in front of itself, and the blank step is dark.
- `circle-chain`: circle centres are hashed per step from `:seed`; the legacy
  ring buffer filled up over the first steps, the import starts full.
- Legacy effect keys carry over as cue `:effect-key`/`:end-keys`: launching a
  pad ends running pads with the same key. Aim fan, Twirl and both inline Can
  Cans share `:movement`; the two `:move-all` can-cans end `:movement` cues,
  but not the other way round (those listed `:move-moving`, which no pad here
  uses), and end each other. The three sweeps share `:moving-mini-sweep`. A
  pad already releasing is left to finish.

`gather-orbit` is new, from Joen's description: the heads hold a spread line,
join on one point, circle around each other, then spread back out and repeat.
Each part lasts `:bars`. The meeting point defaults to the air in front of the
truss, which the truss heads reach looking down and the floor heads looking up.

## Pointing pages

Legacy pages `[2 0]` aim, `[3 0]` direction, `[4 0]` pan/tilt as a direction
and `[5 0]` raw pan/tilt. Columns 0–6 are the legacy moving heads in order
(`:moving-1`, `:moving-2`, `:moving-3`, `:moving-mini-1` to `-4`); column 2,
`:moving-3`, is skipped on every page.

| Row | Cue | What it does |
| --- | --- | --- |
| 0 | `<kind>-<head>` | The head alone, pointed by its own parameters (`x y z` or `pan tilt`). |
| 1 | `<kind>-<head>-a` | The head joins group A: it reads the group's point from show variables `[:legacy-pointing <kind> :a :x]` and so on, so every head in A points the same way. |
| 2 | `<kind>-<head>-a-flip` | As row 1, mirrored by `[:legacy-pointing <kind> :a :mirror-x]` and `:mirror-y` (−1 mirrors). |
| 3, 4 | `…-b`, `…-b-flip` | The same for group B. |
| 7 | `<kind>-lfo-<head>` | Each pointing variable on its own sine, with `min`, `max`, `bars` and `phase` per variable. |

The group variables start at the legacy start values, and the mirrors
unmirrored. Column 7 rows 1–4 are the group flip cues (`pointing-flip-<kind>-<group>-x`
and `-xy`): while one runs, its cue `:variables` set the group's mirror
(`:mirror-x` −1, and `:mirror-y` −1 for XY), as the legacy transform variable
effect did; when it ends the mirror is back. A mirror variable set by hand
while a flip runs keeps the hand-set value. Raw pan/tilt cannot be mirrored,
as in the legacy code, so its flip pads change nothing.

Every pad in a head's column, the LFO included, shares the legacy effect key
`<kind>-<head>` (`:aim-moving-1`, `:pt-raw-moving-mini-2`, …), so launching
one ends the head's other pointing pad on that page.

## Effects page

Legacy page `[0 2]`, built by `tolglow.page/effects`. Pads are legacy `[x y]`.
The page placed some cues with `tolglow.cue/put`, which fills a column upwards
from the row the previous `put` reached: Reset metronome landed on `[2 0]`,
Reload, Clear FX and Clear errthin on `[3 1]` to `[3 3]`, and the four confetti
pads on `[5 4]` to `[5 7]`. The third confetti replaced the `:bloom-link` cue
set on `[5 6]` earlier, so that cue never had a pad and is not imported.

| Pad | Cue | Legacy source |
| --- | --- | --- |
| 0, 7 | `fx-bloom-moving-mini` Bloom minis | tolglow.cue/bloom :moving-mini, :green |
| 5, 7 | `fx-confetti-4` Confetti 4 | tolglow.cue/confetti nil, :color :orangered (via cue/put) |
| 6, 7 | `fx-bloom-keyhole-held` Bloom keyhole (held) | tolglow.cue/bloom nil, :purple, :held true (never read), :keyhole? true, :priority 1000 |
| 0, 6 | skipped: no LED strips or tube | tolglow.cue/bloom :strip, :blue, :keyhole? true |
| 5, 6 | `fx-confetti-3` Confetti 3 | tolglow.cue/confetti nil (via cue/put; covers :bloom-link) |
| 7, 6 | `fx-sparkle-purple` Sparkle purple | tolglow.cue/sparkle nil, (color/s -0.20 (color/h 0.30 :purple)) |
| 0, 5 | skipped: no LED strips or tube | tolglow.cue/bloom :tube, :blue, :param-type "sawtooth" |
| 1, 5 | skipped: code cue | tolglow.cue/code "Randomize colors beat" |
| 4, 5 | `fx-pinstripe-4` Pinstripe 4 | tolglow.cue/pinstripe nil, lightpink1, orchid2, white, lightsalmon1 |
| 5, 5 | `fx-confetti-2` Confetti 2 | tolglow.cue/confetti nil (via cue/put) |
| 7, 5 | `fx-sparkle-red` Sparkle red | tolglow.cue/sparkle nil, (color/s -0.30 :red) |
| 0, 4 | `fx-bloom-random-halo` Bloom random halo | tolglow.cue/bloom nil, :orange, :halo? true, :param-type "random" |
| 1, 4 | skipped: code cue | tolglow.cue/code "Randomize each bar" |
| 4, 4 | `fx-pinstripe-3` Pinstripe 3 | tolglow.cue/pinstripe nil, indianred, khaki, cadetblue |
| 5, 4 | `fx-confetti` Confetti | tolglow.cue/confetti nil, :aim? false (via cue/put) |
| 6, 4 | skipped: no LED strips or tube | cue :bloom-link2-strip, tolglow.fx/bloom ledstrips |
| 7, 4 | `fx-sparkle-blue` Sparkle blue | tolglow.cue/sparkle nil, (color/l -0.20 :blue) |
| 0, 3 | `fx-bloom-halo-mods` Bloom halo mods | tolglow.cue/bloom nil, :yellow, :halo? true, :mods? true |
| 3, 3 | skipped: code cue | tolglow.cue/code "Clear errthin" |
| 4, 3 | `fx-pinstripe-2` Pinstripe 2 | tolglow.cue/pinstripe nil, blue, red |
| 7, 3 | `fx-sparkle-blue-2` Sparkle blue 2 | tolglow.cue/sparkle nil, (color/l -0.20 :blue), :param-type "sine" (unused) |
| 0, 2 | `fx-bloom-keyhole-mods` Bloom keyhole mods | tolglow.cue/bloom nil, :orange, :mods? true, :keyhole? true |
| 1, 2 | skipped: code cue | tolglow.cue/code "Randomize Cue Alpha" |
| 3, 2 | skipped: code cue | tolglow.cue/code "Clear FX" |
| 4, 2 | `fx-stripe-pan` Stripe pan | tolglow.cue/stripe nil, pan/tilt [-30 0] [30 0] (ignored: tilt 10/45) |
| 6, 2 | `fx-bloom-stripe-2` Bloom stripe 2 | cue :bloom-stripe-2, tolglow.fx/bloom (all-fixtures), random width, alpha from fraction |
| 7, 2 | `fx-bloom-keyhole` Bloom keyhole | cue :bloom-keyhole, tolglow.fx/bloom (all-fixtures) :keyhole? true |
| 0, 1 | `fx-bloom-held-halo` Bloom held halo | tolglow.cue/bloom nil, :purple, :halo? true, :param-type "held" |
| 1, 1 | skipped: code cue | tolglow.cue/code "Randomize Cue Colors" |
| 3, 1 | skipped: code cue | tolglow.cue/code "Reload Cues" |
| 4, 1 | `fx-stripe-tilt` Stripe tilt | tolglow.cue/stripe nil, pan/tilt [0 10] [0 45] |
| 5, 1 | skipped: no LED strips or tube | cue :bloom-link-strip-tol, tolglow.fx/bloom ledstrips :color :black |
| 6, 1 | skipped: no LED strips or tube | cue :bloom-stripe, tolglow.fx/bloom ledstrips |
| 0, 0 | `fx-bloom-black` Bloom black | tolglow.cue/bloom nil, :black |
| 1, 0 | skipped: code cue | tolglow.cue/code "Randomize Cue Vars" |
| 2, 0 | skipped: code cue | tolglow.cue/code "Reset metronome" |
| 5, 0 | `fx-bloom-reverse` Bloom reverse | cue :bloom-reverse-tol, tolglow.fx/bloom (all-fixtures) :color :black, held |
| 6, 0 | `fx-bloom-mod` Bloom mod | cue :bloom-tol, tolglow.fx/bloom (all-fixtures) :fraction (param/rng :max 0.5) :width 0.2 |

Cues keep their legacy priorities (20 for sparkles and `cue/bloom` pads, 10
for confetti, 0 for stripes and pinstripes, and the pads' own 1000 to 2001).
`fx-bloom-reverse` is a held cue (`:launch-mode :held`). "Bloom keyhole
(held)" passed `:held true`, which `cue/bloom` never read, so it toggles like
the other pads.

### Code cues

A cue cannot run code, so each code pad is skipped with a reason naming what
replaces it:

| Legacy pad | Tolglow replacement |
| --- | --- |
| Reset metronome | None: `:transport/set` takes only `:bpm`, `:playing?` and `:meter`. An external MIDI clock's Start restarts the beat at 0. |
| Randomize Cue Vars, Randomize Cue Colors | Cue variations, one running cue at a time (`:cue-variation/apply`, the variation pads). Nothing randomizes every cue. |
| Randomize Cue Alpha | `:instance/opacity-set` sets an instance's opacity; nothing randomizes it. |
| Randomize each bar, Randomize colors beat | None: no command runs on the bar or beat. |
| Reload Cues | Republish a definition with `:registry/publish`; running cues with `:reload-policy :preserve-state` follow it. Or rebuild with `tolglow.legacy-show/model`. |
| Clear FX | Studio's **End every running cue** (`:show/end-all`) or the Push 3 Stop Clip button. |
| Clear errthin | End every running cue as above. Nothing empties the grid; delete cues with `:cue/delete`. |

### How the families came across

- **Blending.** A native effect cannot mix its colour over the lighting
  beneath by a per-head amount. Sparkles, coloured blooms and confetti blend
  by maximum, which matches the legacy output wherever nothing runs beneath.
  Black blooms (`fx-bloom-black`, `fx-bloom-reverse`) multiply the colour
  beneath, so they darken it as the legacy mix toward black did. Keyhole
  blooms multiply the lighting beneath too, as in
  [post-effects](post-effects.md).
- **Bloom.** The band sits at a fraction of each head's distance from the X/Y
  origin, over the furthest of the bloom's own heads, `:width` wide, falling
  off over `:halo` widths. `:param-type` picks the oscillator (sine, sawtooth,
  random steps with a `:seed`, or "held": `param/auto-vm` bound it to a
  missing level, 0, clamped to `:min`..`:max`, so the band sits at `:min`). `:halo?` adds the legacy `:halo` variable (0.15); without it the
  halo is the bloom's built-in 0.5. `:alpha` fades the cue.
- **Keyhole.** As `tolglow.fx/bloom` really drew it: the window and
  everything past the halo keep the lighting beneath, and across the halo it
  fades toward black by at most 20% (the halo weight times 1 − the fixed 0.8
  keyhole opacity), darkest at the band's edge.
- **Mods.** The legacy `:mods?` variables were commented out and the bloom
  never read them, so the modded pads show plain colours. The `:hue-mod`,
  `:saturation-mod` and `:lightness-mod` knobs are kept so the pads show the
  same controls, and change nothing. The template starts for `:hue-mod`
  (0.30) and `:lightness-mod` (−0.7) lay outside their own ranges and are
  clamped to 0.18 and −0.3. `fx-bloom-mod` keeps its own degrees and percents.
- **Sparkle.** Legacy `:chance` was a probability per 40 Hz frame (times
  0.1) and `:fade-time` milliseconds. Time since launch is cut into windows of
  `:fade-time`; each head draws, from its position, the window and `:seed`,
  whether it sparks in a window (the chance of at least one legacy spark in
  that many frames) and when. The newest spark shows. The legacy default
  chance (0.0001) was set for hundreds of strip pixels; on the gig's 16 heads
  it rarely sparks until turned up.
- **Confetti.** Every beat a number of heads between `:min-add` and
  `:max-add` take flakes of one hue, each held for the beat it was born on
  plus `:min-dur` to `:max-dur` beats, as the legacy `clean-flakes` kept them.
  As in the legacy code the hue knobs (degrees, read as turns) wrap to a
  random hue and the saturation percents clamp to 1, then the 0.75 cap. Each
  head takes a flake with probability count / heads, so the count varies
  around the draw. Older flakes sit in layers beneath, blended by maximum. The
  four pads share one effect; each has its own `:seed`.
- **Stripes and pinstripes.** All fixtures fall into columns by exact X
  (tolerance 0), and column *i* joins stripe *i* mod *n*. Each stripe steps
  through the values every `beats / cycles` beats from launch, crossing over
  `:fade` (linearly; the legacy fade followed a sine curve).
  Stripes point the moving heads by pan/tilt in show space; pinstripes colour
  every head.

Differences from the legacy cues:

- Variables the builders never read are left out: confetti's `:beats` and
  `:cycles` (its step line was commented out, so it stepped every beat), the
  unused `:beats`, `:cycles`, `:min` and `:max` of `fx-bloom-mod` and the held
  bloom, the keyhole blooms' colour, and the stripes' `:tolerance`, which only
  mattered when the effect was built. The stripes' `:alpha` is left out because
  a direction cannot fade.
- `fx-stripe-pan`: `cue/stripe` ignored the values the page passed and always
  used tilt 10/45, so both stripe pads do the same, as they did.
- Confetti: `:aim?` was never passed on, so no confetti pad aims.
- The legacy sparkle wobbled each spark's hue up to 35° every frame and
  lightened it as it faded; colour parameters cannot be turned in the IR, so
  sparks keep their colour. `fx-sparkle-blue-2` passed a `:param-type` the
  sparkle never read, so it is `fx-sparkle-blue` on a second pad.
- Random bloom positions and widths ignore `:min-change` (a new value at
  least that far from the last).
- Pads sharing a legacy effect key end each other on launch, as before: all
  sparkles (`:sparkle`), all confetti (`:confetti`), both stripes (`:stripe`),
  the pinstripes (`:pinstripe`) and the six whole-rig blooms (`:bloom`).

## Effects 2 page

Legacy page `[1 2]` (`tolglow.page/effects-2`): colour chases, one-shot
"shoot" cues and Joen's strobe chase tests. Pads are legacy `[x y]`.

| Pad | Cue | Legacy source |
| --- | --- | --- |
| 4, 6 | `chase-blanker-blacker` blanker-blacker | tolglow.page/effects-2 :chase-fade "blanker-blacker" |
| 6, 5 | `chase-shoot-bloom` Shoot bloom | tolglow.cue/one-shot :shoot tolfx/bloom all :width 0.2 :fraction (param/quick-lfo "sine") |
| 4, 4 | `chase-osc` Chase osc | tolglow.page/effects-2 :chase-osc "Chase osc" |
| 6, 4 | `chase-shoot-sparkle` Shoot sparkle | tolglow.cue/one-shot :shoot tolfx/sparkle all :chance 0.3 :fade-time 200 |
| 4, 3 | `chase-test-3` Chase Test 3 | tolglow.page/effects-2 :chase "Chase Test 3" |
| 5, 3 | `chase-color-gap` Color chase gap | tolglow.cue/auto-chase :color-chase :pad? true :pad [(fx/blank)] |
| 6, 3 | `chase-shoot-black` Shoot black | tolglow.cue/one-shot :shoot tolfx/color :black :htp? false |
| 4, 2 | `chase-test-2` Chase Test 2 | tolglow.page/effects-2 :chase "Chase Test 2" |
| 5, 2 | `chase-color-pad` Color chase pad | tolglow.cue/auto-chase :color-chase :pad? true |
| 6, 2 | `chase-shoot-blue` Shoot blue | tolglow.cue/one-shot :shoot tolfx/color :blue |
| 4, 1 | `chase-test-1` Chase Test 1 | tolglow.page/effects-2 :chase "Chase Test 1" |
| 5, 1 | `chase-color` Color chase | tolglow.cue/auto-chase :color-chase |
| 6, 1 | `chase-shoot-blue-htp` Shoot blue (HTP) | tolglow.cue/one-shot :shoot tolfx/color :blue :htp? true |
| 0, 0 | `chase-random` Chase rand | tolglow.page/effects-2 :chase-random "Chase rand" |
| 6, 0 | `chase-shoot-orange` Shoot orange | tolglow.cue/one-shot :shoot tolfx/color :orange |

Each legacy `chase` is one native effect, not a sequence composition: a pad
holds a cue, and the chase positions here are a fading step count, a sine and
a random walk, which an index expression reproduces and a sequence of slots
cannot. The position is Afterglow's step parameter restated: a phase
accumulator that starts on launch, with the fade (`fade`, `fade-fraction`)
centred on each step boundary and eased by the legacy sine curve. Each step's
outputs are weighted by its distance from the position, so neighbouring steps
crossfade, `:bounce` plays the elements and back through the middle ones, and
an unlooped chase (Chase osc and rand) is blank outside its elements.

- **Strobes.** The page's `strobe` (`tolfx/color-strobe`) drove each
  fixture's strobe channel. Here it gates the colour on the transport beat:
  `level`/100 of `:strobe-rate` flashes per beat (default 8), on for
  `:strobe-duty` of each flash. The flash is white: `color-strobe` passed its
  colour under a key `param/color` never read, and the page's percent
  lightness clamped to 1. The
  dimmer goes to full, highest-takes-precedence, as `dimmer-effect` did.
- **Colours.** Colour steps replace, as Afterglow colour effects did. Blank
  steps, and steps for the strips, the tube and `:moving-beam` (never a
  fixture name, in the legacy config either), keep their place and timing and
  leave the chase's colour targets to the cues beneath, crossfading with the
  step fade, as before.
- **blanker-blacker** only darkens, so its colour output is a grey mask that a
  layer transform multiplies the colour beneath by: blank steps do pass
  through and black steps fade it to black. Its second step, a global dimmer
  at 0, was highest-takes-precedence and changed nothing; it is blank here.
- **Shoot pads** launch as four-beat one-shots (`:launch-mode :one-shot`, the
  effect's `:duration`), crossfading in from the lighting beneath over a beat
  (`:fade :mix`), as the legacy one-shot did. `tolglow.cue/one-shot` ran a
  fade-in, four beats and a fade-out as a chase; its fade-out was cut short
  when the chase ended, as the one-shot's release is here.

Differences from the legacy cues:

- Chase Test 2 used a step parameter shared by the page and created when the
  page was built, so its steps were locked to an arbitrary transport origin.
  Here it starts on its first element when launched.
- Chase Test 3's position was `param/rng` per beat; `:beats`, `:cycles` and
  `:fade-fraction` never reached it. They do here, and their defaults give
  the legacy beat and fade. Each step's value hashes the step and `:seed`;
  `min-change` is not carried over.
- Chase osc and Chase rand drew their bloom fraction once per launch (and
  Chase osc a hue shift that `color/like` ignored). The fraction hashes
  `:seed` here. Their sparkle and bloom are restated as below.
- The auto-chase pads' `fade-fraction` variable (and its `min`, `max`,
  `phase` and `min-change`) reached nothing; the fade was fixed at 0.25.
  `fade-fraction` sets the fade here, at the same default.
- blanker-blacker's `sine-curve` variable reached nothing; the fade is always
  eased.
- `color/like` added a random spread to each named colour; the import uses the
  colour itself.
- Shoot bloom passed a 0–255 sine as the bloom fraction (0–1), so it only
  showed near the bottom of each 4-beat swing. Here the sine spans 0–1.
- Sparkles drew per frame; here each head draws once per `fade-time` (at its
  own offset) with the chance of at least one legacy spark in that time,
  hashed from the head, the slot and `:seed`.
- Pads sharing a legacy effect key end each other on launch, as before: the
  three Chase Tests (`:chase`), the three colour chases (`:color-chase`) and
  the six shoots (`:shoot`). The other chases keep their own keys.

## Colour pages

Legacy pages `[0 1]` (all fixtures, then each legacy group) and `[1 1]` (a
column per main fixture unit), built by `tolglow.page/color`: one
`tolglow.cue/color` per column and per colour, rows from the bottom royal
blue, purple, orange, red, forest green, pink, white and black. Column *i*,
row *j* runs at priority *i* × *j*, as the page set it, so higher columns and
rows win where groups overlap. Each cue has the legacy `:color` and `:alpha`
variables and replaces the colour beneath. `:alpha` scales the colour toward
black, as on the other imported pages; the legacy alpha faded from the colour
beneath. The legacy page spread each colour
with `color/like`; the import takes the named colour. The `:cob`, `:strip` and
`:tube` columns (page `[0 1]`) and `:moving-3`/`:moving-4` (page `[1 1]`) are
skipped: never patched at the gig.

Colour cues for one group shared a legacy effect key, `<group>-color`
(`:color` for all fixtures), and still do: launching one ends the colour
running in its column. Colours in different columns run together, and the
higher priority wins where groups overlap. Column 0 and row 0 all run at
priority 0, so there the last launched colour wins.

## Modulator page

Legacy page `[2 2]` (`tolglow.page/modulator`): four post-effects that change
every colour beneath them through a layer program.

| Pad | Cue | Does |
| --- | --- | --- |
| 3, 4 | `modulator-saturation-saw` (10000) | adds saturation by a rising sawtooth between `:min` and `:max` (0–1) |
| 3, 2 | `modulator-saturation-square` (10000) | adds saturation by a square wave between `:min` and `:max`, clamped to −1..1 |
| 3, 1 | `modulator-hsl` (30000) | turns hue by `:hue` radians, takes away `:saturation` and `:lightness` where negative |
| 3, 0 | `modulator-hue-sine` (30000) | swings hue by a sine between `:min` and `:max` radians |

As written, the legacy transformers passed the colour beneath to
`param/color` under `:color`, a key it never read, so every colour came out
black (grey with a positive HSL lightness). The import does what the code does
once that key is fixed: `sat-transformer` and `color-transformer` added to the
HSL saturation, lightness and hue, hue in radians (thi.ng's `rotate-hue`).
With the defaults the square holds +1 (fully saturated) for the first quarter
of each cycle and −1 (grey) for the rest, and the hue sine spins the hue
round several times a cycle.

A layer can raise saturation toward a floor (`:color-guard`) or dim,
desaturate and turn the hue (`:color-grade`), so the HSL cue scales and
desaturates rather than shifting HSL, positive HSL saturation and lightness
do nothing, and raised saturation eases toward its value. The legacy
`color-transformer` also left colours darker than 10% lightness alone; here
every colour is graded.

## Channel-control pages

Legacy pages `[2 1]` (red, green, blue, white, amber, UV), `[3 1]` (fog,
movement speed, pan, tilt, white, strobe, focus) and `[0 3]` (the pixTol
strip control channels), built by `tolglow.page/channel-control`: a column per
channel and a row per oscillator type (held, level, random, sawtooth,
triangle, sine, square), each a `tolglow.cue/auto` with `tolglow.fx/channel`.
Each cue writes the channel's native attribute untargeted, so it reaches
exactly the heads with that channel, and uses the main dimmer page's
oscillators and variables (DMX bounds as unit levels). Like `fx/channel` it
replaces what is beneath, at priority 10. The legacy rows of one channel
shared an effect key (both `:white` columns too), and still do: launching one
ends the others with the same key, `<channel>-channel`.

Skipped: amber and UV (no gig fixture had them), fog and focus (likewise),
movement speed (no native attribute), and the whole pixTol page (the strips
were not patched).

## Not yet imported

Every page in `tolglow.config/pages` is imported except `:testing` (`[3 2]`),
whose builder created no cues. The 19 saved compound cues in the legacy
`macros.clj` live in Joen's private archive, not in this repository.
