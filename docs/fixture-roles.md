# Fixture roles, reference rigs and retargeting

A fixture role says what job a fixture does in a rig, in words no venue owns.
Cross-rig work reads roles where it would otherwise read a venue's group tags:
retargeting an agent decision onto a reference rig ([#858](https://github.com/tolgraven/tolglow/issues/858)),
and later the translation of a whole show ([#861](https://github.com/tolgraven/tolglow/issues/861), [cross-rig research](research/native-agent/cross-rig.md)).
Source: [`tolglow.rig.roles`](../src/tolglow/rig/roles.clj),
[`tolglow.rig.reference`](../src/tolglow/rig/reference.clj),
[`tolglow.rig.retarget`](../src/tolglow/rig/retarget.clj) and
[`tolglow.rehearsal.retarget`](../src/tolglow/rehearsal/retarget.clj).

## The vocabulary

A role is a zone, a function and an optional ordinal, written as one keyword:
`:back.beam`, `:front.wash`, `:floor.wash.2`. Version 1 of the vocabulary is
closed:

| Facet | Words |
| --- | --- |
| Zone | front, back, side, floor, overhead, audience, set |
| Function | wash, beam, blinder, strobe, pixel, key, atmosphere |
| Ordinal | 1 to 99, optional |

A later version may add words; it never changes what an existing word means.
Venue group tags stay as they are, beside the roles.

## Declaring roles

A rig declares roles under `[:rig :roles]`:

```clojure
{:version 1
 :assignment {:front.wash [:wash-1 :wash-2]   ; fixture or head IDs
              :back.pixel [:tube-1]}}         ; a pixel layout ID names all its heads
```

The rig validator checks the assignment with the rest of the rig: every role
is in the vocabulary, a fixture holds at most one role, and a role never reuses
a patch group's name. An ID the rig no longer has is not an error, so deleting
a fixture never blocks a rig edit; `roles/report` lists such IDs and the units
without a role. Roles are saved with the show.

A declared role resolves as a group through the ordinary target narrowing, so a
cue with `:selector {:group-id :front.wash}` (or `(roles/selector :front.wash)`)
launches on any rig that declares the role, with no fixture ID in the cue.
Removing a declaration takes that role out of the picker even while its scene
still runs on captured fixtures. A rig without the declaration can use the
same name for an ordinary patch or scene group. An ordinal role also answers to
its base role: `:floor.wash` takes `:floor.wash.1` and
`:floor.wash.2` together unless the rig declares `:floor.wash` itself.

```clojure
(require '[tolglow.rig.roles :as roles] '[tolglow.show :as show])
(def proposal (roles/propose (:rig (show/snapshot runtime))))
(:assignment proposal)                          ; correct it, then declare it:
@(show/submit! runtime :rig (roles/assign (:rig (show/snapshot runtime)) (:assignment proposal)))
(roles/members (:rig (show/snapshot runtime)) :front.wash)
```

## Proposals

`roles/propose` suggests a role for every unit (a fixture, or one pixel layout
with all its heads) from its kind, capabilities and position normalised to the
rig's bounding box (`npos`, −1 to 1 per axis, as in the agent observation).
The function comes from the heads (pixels, fog, pan and tilt with a beam of at
most 30°, a patch type of blinder or strobe, otherwise a wash). The zone comes
from height (below 1 m is floor), the lateral edge below three quarters of the
rig's top (side), depth in the rig box (front or back third), and otherwise
overhead or set. Every unit carries its reason. `key`, `audience` and ordinals
are never proposed. A proposal is a statement about the venue that data cannot
check, so the operator corrects it before declaring it.

Proposed today (not declared; the operator's corrections go on #858):

| 2023 gig rig | Fixtures |
| --- | --- |
| front.wash | the ten washes, `wash-1` to `wash-8`, `wash-2-1`, `wash-2-2` |
| front.beam | `moving-mini-1` to `moving-mini-3` |
| floor.beam | `moving-2`, `moving-mini-4` |
| set.beam | `moving-1` |

| Showcase rig | Fixtures |
| --- | --- |
| overhead.beam | `beam-1` to `beam-6` (the back truss sits mid-depth among the rig's heads) |
| floor.beam | `mover-1` to `mover-4` |
| side.wash | `wash-1`, `wash-2` (booms) |
| floor.wash | `wash-3`, `wash-4` |
| overhead.blinder | `blinder-1`, `blinder-2` |
| floor.atmosphere | `hazer-1` |
| back.pixel | `tube-1` to `tube-8` |
| front.pixel | `ribbon` |

## Reference rigs and rig.sig

The reference rigs are ordinary rig data with declared roles, built from fixture
types the showcase rig already publishes. Each is one class:

| Rig | Content | Roles |
| --- | --- | --- |
| `:pars` | 4 front and 2 back RGBW pars | front.wash, back.wash |
| `:pars-strip` | 4 front and 4 back pars, a 48-pixel strip upstage | adds back.pixel |
| `:movers-pars` | 4 front and 4 back pars, 4 moving heads upstage | adds back.beam |
| `:movers-pars-pixels` | pars, 4 narrow beams, 2 blinders and 6 pixel tubes upstage | back.beam, back.blinder, back.pixel |

`(reference/model id)` is a show model on one; the proposal on each agrees with
the roles it declares.

`rig.sig` version 1 (`reference/signature`) is a fixed-length descriptor of 16
numbers in 0…1: unit and pixel counts on a log scale, the share of movers,
static heads, pixel layouts and atmosphere, width, height and depth, median
spacing, height layers, left–right symmetry, and the shares of colour, white,
strobe and narrow-beam heads (`reference/signature-fields`). `reference/distance`
is a weighted root mean square difference that weighs what kinds of head a rig
has above its height or spacing. `reference/classify` gives the class of the
nearest reference rig. The learning lane may cluster by it later (#847).

| | gig | showcase | pars | pars-strip | movers-pars | movers-pars-pixels |
| --- | --- | --- | --- | --- | --- | --- |
| gig | 0.00 | 0.28 | 0.25 | 0.26 | **0.17** | 0.25 |
| showcase | 0.28 | 0.00 | 0.40 | 0.28 | 0.33 | **0.14** |
| pars | 0.25 | 0.40 | 0.00 | 0.20 | 0.16 | 0.30 |
| pars-strip | 0.26 | 0.28 | 0.20 | 0.00 | 0.24 | 0.17 |
| movers-pars | 0.17 | 0.33 | 0.16 | 0.24 | 0.00 | 0.25 |
| movers-pars-pixels | 0.25 | 0.14 | 0.30 | 0.17 | 0.25 | 0.00 |

## Retargeting agent decisions

`retarget/retarget` takes a source show model, a target (a reference rig ID or
any show model) and recorded decisions (`{:id :calls [{:id :name :arguments}]}`,
the tool calls a provider streams). It lifts the source show's cues to roles: a
cue whose fixtures are exactly one role on the source rig becomes a cue on that
role, and its effect loses its fixture targets.

The policy is report, do not substitute, and what cannot be carried stays
dark. A cue that cannot be lifted becomes a **dark slot**: a cue with the same
ID, categories, parameters (less any position) and duration whose effect
writes to no head. The calls keep naming it, so an auto plan picks from the
same pool, with the same seed, as on the source: a dropped cue's turns stay
dark and never pass to the cues that were carried. A carried cue that lights
more heads on the source than a configuration's `:max-lit`, so that
configuration could never choose it there, is replaced in that configuration
by a held-dark twin (`<id>-held-dark`). A scope of `:all` or a page is listed
out as the source's cue IDs. A change whose scope holds nothing the target can
play becomes `{:enabled? false}` on the same line. Each of these is listed
with its reason:

| Reason | Meaning |
| --- | --- |
| `:no-matching-role` | the cue's fixtures are not exactly one role (with the count and the roles they overlap) |
| `:world-space` | a spatial volume, position parameter, aim point or position sampling in source metres, or a call that names a source position |
| `:role-absent` | the target does not declare the role |
| `:show-control` | a show-control cue |
| `:held :dark` on a cue | it plays as a dark slot |
| `:slot-held-dark` | a call names dark slots; their turns stay dark |
| `:exceeds-max-lit-on-source` | a carried cue is held dark under this `:max-lit` |
| `:all-slots-dark` | nothing in this change lights on the target |
| `:held-dark` | nothing in scope exists on the target; auto is disabled on the same line |
| `:named-fixtures`, `:fixture-reference` | a call or definition names fixtures |
| `:instance-reference` | a call names a running instance |
| `:cue-not-carried`, `:no-event-carried`, `:scope-listed` | what is left of a schedule or scope |
| `:unsupported-tool` | a tool retargeting does not handle yet |

Whether a dropped cue's turns should instead pass to the carried cues is an
open operator decision (raised on PR #943); stay-dark is the default.

The record (`tolglow-retarget/1`) holds the role-addressed definitions and the
dark slots, the rewritten decisions, the report, whether the source roles were
declared or proposed, the source and target classes, and a digest. It holds no
fixture ID, address or position of either rig, and refuses to emit if an
identifier field names a fixture of either rig or any value repeats a source
position.

```clojure
(require '[tolglow.rehearsal.retarget :as rr] '[tolglow.rig.retarget :as retarget]
         '[tolglow.rehearsal.passage :as passage])
(def club (passage/club 670))
(println (retarget/summary (rr/record club :movers-pars)))
(def take (rr/run-take club :movers-pars))   ; real show owner, captured output
(rr/output-digest take)
```

The #670 club take carries its wash and strobe cues (`front.wash` on every
reference rig). The movers' cues, the accent, the stem hits and the spotlight
use fixture sets no gig role matches and play as dark slots. Replayed on each
reference rig, the wash look launches in exactly the turns it had on the
source (37 in the groove, 35 in the return, none in the breakdown), the
breakdown and the quiet section stay dark, only the front washes ever light,
the target lights only on frames where the source lit its washes, and the
output digest is identical run to run.

## Not yet

- Group-local frames, in-role fixture assignment and spatial scaling are the
  cross-rig pipeline's (#883). Retargeting maps whole roles only.
- Signals, stems and capability substitution are not retargeted (#884 to #886).
- Studio lists declared roles as groups in the cue target picker and keeps role
  members through a rig editor save, but cannot propose, edit or show roles,
  or run a retargeting. See [REPL and Studio parity](repl-studio-parity.md#declare-fixture-roles).
