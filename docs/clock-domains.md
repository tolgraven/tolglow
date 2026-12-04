# Clock domains, loops and seeks

`tolglow.clock/rebase` handles an explicit change of musical clock origin while
preserving progress through running local effects. A Live loop, seek, or switch
of clock source must not strand a one-shot, rewind an attack, consume an enormous
random backlog, or freeze a sequence behind its monotonic-beat guard.

The helper is pure. It transforms the model's known musical anchors and returns
a new model; it does not restart effects, launch/release cues, read a clock,
consume RNG, send output, or mutate the input. The host detects a source change,
source-epoch change or backward beat, applies the helper once, then performs its
normal composition/modulation/engine tick.

```clojure
(require '[tolglow.clock :as clock])

(clock/rebase show
  {:beat 1.0 :time-ms 42000.0 :bpm 128.0 :playing? true
   :meter {:beats-per-bar 4 :bars-per-phrase 4}
   :source :ableton :source-epoch 3})
```

Only `:beat` is required. The old coordinate defaults to
`[:transport :beat]`; `:from-beat` can explicitly identify an earlier captured
origin when a boundary has already obtained another snapshot. The shift is:

```text
offset = new external beat - old external beat
new local anchor = old local anchor + offset
```

For an effect started at beat 8 and currently at beat 9, seeking to beat 1 moves
its start to beat 0. Its elapsed progress stays one beat. Seeking to beat 0 moves
that historical start to -1; negative historical anchors are valid and necessary.

## Three meanings of time

| Domain | Meaning after a musical seek |
| --- | --- |
| Absolute musical position | Follows the newly captured transport beat. Explicit absolute beat/bar/phrase oscillators intentionally move to the new position. |
| Local musical progress | Start/release/window anchors shift with the origin. Elapsed oscillators, envelopes, one-shots, sequence slots, modulation glides and scheduled musical intervals preserve their progress. |
| Host milliseconds | Remain monotonic and keep their existing origin. Millisecond envelopes, deadlines, observation age and pause offsets do not jump with the song position. |

The compiler's default `:beat`/`:bar`/`:phrase` clock is elapsed. The explicit
`:clock :absolute` variant reads global transport position. Rebasing changes
their inputs according to these separate meanings; it does not rewrite their
expression definitions or reinterpret declared durations.

A supplied `:time-ms` is a host capture timestamp, not the song's elapsed
milliseconds. It may advance transport metadata but must not precede the model
or existing transport wall time. The normal engine tick advances model
`:time-ms`. BPM must remain within the shared `[1,1000]` domain; meter and play
state are validated before the new model is returned. Optional source/source-epoch
metadata is retained in transport for host discontinuity detection.

## Transport stop

Stopping the transport pauses every change over time, and play resumes it from
where it was. Nothing is told to end and nothing is given time to finish. A move,
ramp or tween towards a target is a parameter driven by a modulator, so it
pauses like any other effect. Resuming never catches up on the stopped interval.

Beat progress stands still because the transport beat stops. Millisecond
progress has no frozen coordinate of its own, so the show owner applies
`tolglow.clock/hold` once per frame whose preceding transport state was stopped,
before commands and advancement:

| Owned state | What holding does |
| --- | --- |
| Running instances | `:system :clock-offset-ms` and `:transport-held-ms` grow by the held interval, so the private clock reads the same time it had at the stop. This covers system attack/release, authored envelopes and release tails, timed durations, output tweens, `:time` expressions, `:period {:ms …}` oscillators and step deltas. |
| Explicitly paused instances | Only `:transport-held-ms` grows. Their private clock is already frozen and `:instance/resume` recomputes the offset over the whole pause, stop included. |
| Show transport | `[:transport :held-ms]` grows by the held interval: the show-level counterpart of an instance's `:transport-held-ms`. It is absent until the first stop. |
| Signal phases without an activation | Millisecond periods read the show clock (see below). |
| Scheduler ramps with `:over {:ms …}` | `:start` and `:end` shift by the held interval. |
| Response envelopes | Millisecond start/release anchors shift. Each selected instance samples its private clock plus its `:system :transport-held-ms`, so a stop holds the response for every instance while an explicit pause still holds it for that instance only. |
| Routing ADSR envelopes | Millisecond start/release anchors in `[:routing :state :routes]` shift (`integrations.patch/hold-clock`). Beat envelopes already stand still, so both units hold. A gate that opens during a stop starts its attack on play. |
| Energy conductor | Decisions, pending corrections and target slew read the show clock (see below). |
| Output response | Attack/release of delivered light (`:output-response`) reads the show clock: it freezes on the stop frame's committed level and resumes exactly on play. |
| Auto planner with a millisecond interval | Interval timer and `:next-at-ms` shift. Beat intervals already wait for play. |
| Millisecond sequences | Unchanged: their logical clock accumulates only intervals that began playing. |
| Spatial physics | Unchanged: the simulation reads `:playing?` and advances no physical time while stopped. |
| Instrument stems | Stem onsets are dropped, not queued, and stem level ports are not fed, so their routes hold; the onset port only advances its count. Play resumes from fresh audio with no backlog ([stems](stems.md)). |

The show clock is host `:time-ms` less `[:transport :held-ms]`
(`autopilot.signal/show-clock`). It is continuous and nondecreasing, and equals
host time for a show that has never stopped.

- **Signal phases.** Autopilot, HDR, spatial and lighting-budget signals with a
  millisecond period read it. That covers `:phase :global` (the default) and
  named signals. A `:phase :local` phase measured from a captured start clock
  subtracts only the time held since that start, which the start clock records
  as `:held-ms`. A phase measured from an activation reads its private clock,
  which already holds.
- **Energy conductor.** Its decision cadence, pending corrections and target
  slew (`:target-response`) read it, so a millisecond `:interval` keeps its
  place across a stop and no decision is due on play. No decision fires while
  stopped. The slew holds its value; it already held while `:playing?` was
  false, and the interval ending on the stop frame is the one frame it does not
  use. The play frame loses nothing, because that interval was stopped time.
  Observation of delivered light keeps the host clock and, like the rolling
  statistics, counts only intervals that began playing.
- **HDR rendering.** The running-cues pause look keeps applying standalone or
  conductor HDR at the held show time. Ambient lighting, blackout, master
  zero and calibration take precedence. Operator changes such as moving the
  master fader still apply immediately while stopped.
- **Output response.** A transport stop no longer bypasses the response. On
  the stop frame it advances over the last playing interval, then stands still,
  and play continues from that level with no jump on either edge. Blackout,
  master zero, calibration and the ambient pause look still bypass it.

All of this lives in saved state, so a show saved during a stop resumes from
the held position after import. A Room scene-draft audition replays the same
holds as the live show. Link play/stop following drives the same transport
`:playing?` state as a local stop, so it takes the same path.

These keep the wall clock on purpose, because they are not show progress:

- **Safety and paused-lighting looks.** Blackout, the ambient pause look,
  master and the show blackout act immediately.
- **Explicit `:instance/pause`.** An operator pause is its own control and
  outlives transport stop and play.
- **Output timing.** Physical packet deadlines, presentation scheduling and
  frame timestamps follow the device clock.
- **Inputs and their shaping.** Sensor envelopes, routing gates, smoothing and
  observation timeouts follow live input, which keeps arriving during a stop,
  like a fader the operator moves. A routing gate still opens and closes during
  a stop; only its ADSR envelope holds. Instrument stems are the music
  itself, not an operator input, so they pause instead (table above). Beat-unit smoothing and timeouts stand
  still with the beat, as before.
- **The audio fog pulse.** The audio-reactive fog request
  (`lighting-capacity/fog-policy`) is cancelled on stop, not paused. While the
  transport is stopped the fogger must not emit, so a pause could only cut the
  0.4 s pulse and replay its remainder on play, seconds or minutes after the
  audio crossing that triggered it. The 0.4 s on and 6 s rest are the fogger's
  duty limits (`:fogger :duty`), physical time for the machine and the room, so
  a stop counts as rest. The pulse follows live audio and its state is frame
  output, never saved show state.
- **Physical estimates.** The venue fog estimate decays as real fog does. The
  Room preview's own interpolation and fog drawing are presentation and never
  advance show state.
- **Leases and liveness.** Held web launches expire after a client disappears,
  measured in host time.

`tolglow.transport-pause-test` checks each category through the real show owner
and a capture sink: start the change, stop part-way, hold five seconds, play,
and require the output to move normally into the stop frame, stay frozen and
continue without a jump. The output-response cases also match a never-stopping
twin frame for frame, shifted by the held interval. Beat
scenarios, the global millisecond oscillator, both routing envelope units and
the energy conductor's slew and cadence and the output response's attack and
release run at 70, 120 and 180 BPM. The held show clock also survives a backup round
trip, and a show saved without it reads host time as before.

## Covered state

The transformation visits explicit owned fields, not arbitrary recursively
matching keys:

| Subsystem | Musical fields shifted |
| --- | --- |
| Engine instances | `:started-at-beat`, `:release-at-beat`; `:started-at` in normalized duration/release timers only when their `:duration :unit` is `:beats`. |
| Engine bookkeeping | `:last-frame-beat`, preserving the relationship to the last successful frame. |
| Instance system controls | `:system :last-clock :beat`, `:paused-clock :beat`, and beat-based `:gate :timer` anchors. |
| Response envelopes | State `:started-at-beat` and `:released-at-beat`. |
| Beat sequences | State start/last beats, start/last positions, and current step start/end beats. |
| Auto planner | Beat interval timer anchor and `:next-at-beat`. |
| Parameter modulation | Anchor/next beat, interpolation boundaries, finite human-hold deadlines and last beat, through `modulation/rebase-clock`. |
| Signal routing | The `:routing :state` clock/observation/envelope musical anchors, through `integrations.patch/rebase-clock`; queued `:pending` observations and learned `:ports` clock beats shift by the same offset. |
| Beat scheduler | Through `event-subscribers/rebase-clock`: relative subscriber and scheduled waits (`:due-beat`, the triggering event's `:time :beat`); beat ramps' `:start`, `:end` and `:due-start`; recent outcomes' `:at-beat`, `:due-beat` and beat-ramp `:start`/`:end`, each adding the offset to `:rebased-beats`. Absolute `:at` events behind the new beat are reported missed, and `:grid` steps re-quantize. Millisecond ramps, `:started-ms` and outcome `:time-ms` keep their instants. See [scheduling](scheduler.md#projection). |

Paused effect clock offsets are elapsed quantities, so `:clock-offset-ms` and
`:clock-offset-beats` are preserved. Private system clocks share the global
musical origin and therefore shift. Opaque `:last-input-state` remains untouched.
Millisecond sequence state and its pause-aware logical clock are also unchanged.

The helper retains instance IDs, show epoch, registry and captured definitions,
canonical parameters, arbitrary effect state, seeds, sequence shuffle bags,
visit counts, active tokens, command receipts and controller priority. Duration
lengths and captured meters do not change. Advancing the rebased model, rather
than rebasing itself, performs any next due transition.

Signal routing receives the **same shared offset**, even if its last sampled
clock lagged transport. Current routing clock may move to the new capture while
historical observations acquire negative beat anchors. Their millisecond
timestamps and physical `:observed-at-ms` metadata retain their original age.
The routing boundary's existing current-clock constraints continue to apply.

## Host integration and recovery

Normal increasing beat samples use ordinary advancement. Calling `rebase` on
every frame would freeze local musical progress by moving its anchors every time.
The host records selected source and source epoch in model transport so switching
sources or handling a forward seek can be distinguished from normal progression.
This is wired into `studio/source-clock-model`: it rebases the original model
before merging a discontinuous captured clock, once per source/epoch/backwards
transition. A selected external source that has not supplied a clock pauses local
musical progress until its first capture arrives.

A backward beat rebases local anchors and fences output presentation. On the
same source and epoch, a correction of at most `subscribers/phase-tolerance`
(1/4 beat) keeps the musical targets of scheduled `:grid` and `:at` events,
pending grid cue launches and a scheduled Room apply. They fire once when the
transport reaches their targets (#936). A larger backward jump or an explicit
source or epoch change re-quantizes `:grid` events and marks pending launches
and applies as missed. A forward seek needs an epoch change or an explicit
signal from the source. When tempo-only Link falls back to the local clock, a
short forward step still fires the scheduler events it crosses. Pending grid
launches, the Room apply and output presentation still see the clock change.
The host applies the rebase before composition, modulation, routing and engine
advancement.

An ordinary delayed frame still follows each subsystem's bounded catch-up policy.
For example, modulation preserves every missed random sample within its explicit
budget and reports structured failure above it. A known source seek instead uses
rebasing and preserves the RNG position, without pretending thousands of samples
ran during a transport jump.

The helper returns no partial model when validation fails. Host publication
remains an owned transaction; it must not commit only some shifted subsystems.
This is a musical-origin operation, not a reset of the host wall clock. Restarting
a show and importing a saved show retain their separate epoch/identity policies.

## Saved state and custom effects

The normal schema-2 freeze/read/thaw path accepts negative historical beat
coordinates. Restoring a show remaps active identities and retains local timing;
rebasing afterward moves that saved musical origin to the chosen external source.
The modulation restore helper preserves RNG, schedule and holds through ID
remapping; clock rebasing preserves them through the musical-origin change.

Custom effect state is opaque. A map named `:beat` inside an effect's `:state`, a
waveform definition, a historical event or registry metadata is not automatically
a clock anchor. Effects using the supplied elapsed clock need no extra handling.
A custom effect or future subsystem that owns absolute musical deadlines must
declare its own rebasing contract and be included at this explicit boundary.
There is no speculative recursive rewrite of user data.

## Verification

`tolglow.clock-test` exercises real engine/compiler one-shots, attack/release
continuity, explicit absolute versus elapsed oscillators, response envelopes,
beat and millisecond sequence executions, auto-planner deadlines, routing
envelopes, private pause clocks, and an actual show-file freeze/read/thaw with
modulation. Assertions check retained IDs/state/RNG, exact musical boundaries,
unchanged wall-time anchors and unchanged visible values where continuity is
required. No physical lighting or external Live session is involved.

Source-change detection and adapter timestamp mapping have separate host and
transport tests. Passing this helper's tests establishes the modeled domain
transformation; it does not establish every external device's clock quality.
The [routing host tests](routing-host.md) exercise actual MIDI song-position
source switches and repeated seeks alongside live one-shots and routing attacks.
