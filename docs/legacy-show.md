# Legacy Afterglow show

Joen's own show from the original Afterglow-based Tolglow (2018–2020), imported
as native cues on the [2023 gig rig](gig-2023-venue.md).
[#1483](https://github.com/tolgraven/tolglow/issues/1483) tracks the import;
pages land in slices, and this page lists what each slice brought.

[Source](../src/tolglow/legacy_show.clj) ·
[Movement and pointing](../src/tolglow/legacy_show/movement.clj) ·
[Test](../test/tolglow/legacy_show_test.clj)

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
  rows from the top, so legacy `[x y]` is Tolglow `[x (- 7 y)]`.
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
- **Chases.** Step chases start on their first step at launch and crossfade
  over `:fade-fraction` centred on each step boundary, as Afterglow's step
  params did. Oscillators stay locked to the transport.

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
- The `:movement`/`:move-moving` end keys (launching one cue ended the other)
  are not carried over.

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

The group variables start at the legacy start values, and the mirrors at an X
flip. Column 7 rows 1–4 held the legacy flip cues, which set the group's
transform show variable. A cue cannot write a show variable yet, so those pads
are skipped; set the mirror variables from Compose, **Show variable chains**,
or a knob. Raw pan/tilt cannot be mirrored, as in the legacy code.

## Not yet imported

The main dimmer, colour, effects, effects-2, modulator and channel-control
pages follow in later slices of #1483. The 19 saved compound cues in the
legacy `macros.clj` live in Joen's private archive, not in this repository.
