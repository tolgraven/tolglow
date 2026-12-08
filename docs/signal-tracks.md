# Signal tracks

A signal track keeps the values an audio feature, a stem, a sensor or a
controller delivered while a performance ran, so the performance can be
replayed without its live inputs: on another rig, at another tempo, or as
part of the decision log's show replay. Issue
[#885](https://github.com/tolgraven/tolglow/issues/885), specified in
[cross-rig translation](research/native-agent/cross-rig.md#what-has-to-be-recorded).

[Recording, store and package](../src/tolglow/signal_tracks.clj) ·
[Writer and REPL operations](../src/tolglow/signal_tracks/recorder.clj) ·
[Rehearsal](rehearsal.md) · [Stems](stems.md) · [Live routing](live-routing.md)

## What a recording holds

A recording folds committed show models, in commit order. It reads only what
the frame already resolved and never samples a waveform, a sensor or a random
source again. Three kinds of source make tracks:

| Source | Track ID | Taken from | Extra column |
| --- | --- | --- | --- |
| Routing ports: audio features, stem levels and onset gates, MIDI, automation and control observations | the port's source ID, e.g. `stem/bass/level`, `audio/rms` | `[:routing :ports]`, one row when a port's capture time changed | none |
| Audio events the frame consumed, such as stem onsets | `event/<emitter>/<type>`, e.g. `event/stem/kick/onset` | `[:variables :audio :events]`, one row per event | the event's own beat |
| Parameter writes from human controller surfaces (Push, X-Touch, MPE, MIDI, OSC, Studio, sensors, REPL) | `control/<adapter>/<cue>/<param>@<session>` | accepted numeric `:param/set` commands and optional operator gesture writes | the instance written |

Each track keeps its ID, kind, unit, calibrated range and address (stem,
signal, adapter, cue, parameter), then rows of:

```clojure
[beat time-ms value confidence & extra]
```

`beat` is the transport beat of the frame that resolved the value, `time-ms`
the capture time on the show clock. An event track also keeps the template of
its events (everything but time, beat, confidence and value), so a replay
rebuilds the same event.

New recordings use format 2. Each track keeps one `[sequence segment offset]`
entry per row in `:row-order`. The sequence spans the recording, including
controller writes from different sessions on the same beat. The offset gives
the time of the resolving frame within its segment. It uses beats while the
transport plays and show milliseconds while it is stopped. A bass-pitch track
also stores the indices of rows where the gate closed while routing retained
the last pitch in Hz. Replay uses those rows to release the route at the
recorded frame. The track hash covers the data rows, order and gate closures.
Older tracks without gate information continue to infer an open gate from a
positive pitch.

Each tempo segment keeps its start beat, show time, BPM, play state and show
epoch. A stop, seek, tempo change or epoch change opens a new segment.
`signal-tracks/beat->time-ms` accepts an optional segment index to select a
particular visit to a beat.

Bounds, as a take's parameter moves have them: a track keeps at most
`:max-rows` rows (default 4096, up to 65,536); later rows are counted under
`:dropped` and the track is marked `:truncated? true`. A recording keeps at
most 256 tracks (`:sources-dropped` counts rows of the sources past that) and
1,024 tempo segments. Rows whose segment falls past that bound are omitted.
Any dropped frame, row, source or tempo segment marks the recording
`:truncated? true`.

`signal-tracks/finish` gives a bundle, `{:recording r :tracks {hash track}}`.
The recording names each track by the SHA-256 of its canonical EDN, and the
tracks sit beside it under those hashes. `validate-bundle` checks a restored
bundle against its hashes.

A recording is attached to a `:rehearsal-take`, a `:run-take` or a
`:command-recording` (`:attached-to`). Rehearsal and selected run-record takes
use the same bounded recorder.

## Writing off the frame thread

`tolglow.signal-tracks.recorder/attach!` installs a show frame observer. Under
the owner lock it only offers the committed model, an immutable value, to a
bounded queue (default 1,024 frames) and never waits. One owned thread folds
the queue. A frame the full queue refuses is counted under
`:frames-dropped`, and the recording is marked truncated: a stalled writer
loses rows, never frame time. `finish!` detaches the observer, folds what is
queued and returns the bundle.

Each recording ID has one attached recorder per show. A second `attach!`
for that ID raises `:already-recording` until the active recorder detaches.
Repeated calls to `finish!` return the same bundle, including after the ID
has been attached again.

## Transport stop

A stopped transport holds the beat, so nothing recorded while stopped
advances in beats. Stems are held while stopped (their onsets launch nothing
and their levels stop feeding routes), so a stop adds no stem row at all: the
same take with and without a two-second stop has the same rows at the same
beats, and only the capture times after the stop carry the hold. Ordered
recordings can also pace rows from controllers during a stop using their
offsets in the stopped segment.

## Replay a rehearsal take from its tracks

```clojure
(require '[tolglow.rehearsal :as rehearsal]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.signal-tracks :as signal-tracks])

(def take (rehearsal/run-take (passage/concert 670 :b) {:record-signals? true}))
(def bundle (:signal-tracks take))
(keys (get-in bundle [:recording :tracks]))
;; => ("control/push-3/chorus-wash/level@push-3-rehearsal" ... "stem/bass/level" ...)

(def replay (rehearsal/run-take (passage/concert 670 :b) {:signal-tracks bundle}))
(= (map :dmx-hash (:frames take)) (map :dmx-hash (:frames replay)))
;; => true

(signal-tracks/summary (signal-tracks/track bundle "stem/bass/level") {:grid {:beats 1}})
;; => [{:beat 0.0 :level 0.6 :peak 0.85 :onset? true} ...]
```

With `:signal-tracks`, the passage's stem onsets, stem levels and Push
parameter writes are left out (`rehearsal/signal-input-passage`); section
lines, the agent, Push launches and ends, stops and stem routes stay. Each
row is delivered for its resolving frame. Events enter the capture callbacks'
event queue, port rows form one capture feature block, and controller rows
become `:param/set` commands with their recorded sources and instances.
Ordered recordings match the initial beat, BPM and play state, then follow
those values and the epoch boundary at each recorded transport transition.
A row left behind at a segment boundary is counted as undelivered. A
different initial transport or transition leaves the remaining rows
undelivered. The rehearsal must recreate the recorded instance IDs. `:signal-replay` in the result lists what was delivered.

## Record the next launch in Studio

In **Perform → Tools**, open the **Signal recording** row, choose a cue and select the kinds
of signals to keep. Press **Arm next launch**, then launch that cue from its
usual pad in the same window. Other cue launches leave the selection armed.
With launch quantization enabled, the panel shows when the cue is queued.
Recording begins when the cue fires and includes the end of its release.
**Parameter moves** includes accepted scalar touches, turns and drags from the
operator as well as plain parameter writes. The trace retains each changed
value and Accent's restored value, even if several writes resolve in one frame.

When the panel shows a completed take ID, choose **Save recording**. **Saved
recordings** shows which take the signals belong to, row counts and a per-beat
summary for each track. A cue that misses or is cancelled before launch reports
the failure in the open panel; the closed row names the phase. You can cancel an armed or active capture there.

A stored recording can be loaded by its displayed recording ID with
`(tracks/bundle runtime recording-id)` for the capture-only rehearsal described
below. Keep the matching starting show model and passage when preparing replay.

## Record a selected run take from the REPL

The runtime's run record gives each cue activation its own take ID. Arm the
signal recorder with a fresh launch command ID before submitting the normal
cue launch. The worker starts at the launch's committed frame and keeps
recording until the instance ends, including any release tail. Human
parameter writes are limited to that instance, even when two runs of the
same cue overlap. Source observations come from the show's committed inputs.
Pass `:sources #{:port :event :control}` with any nonempty subset to limit
capture to routed signals, audio events or human parameter writes.

```clojure
(require '[tolglow.show :as show]
         '[tolglow.signal-tracks.recorder :as tracks])

(def capture (tracks/attach-run! runtime {:id "verse-signals" :launch-command-id "verse-record-1"}))
(def launch @(show/submit! runtime :command {:op :cue/launch :command-id "verse-record-1" :cue-id :verse-wash}))
;; ... perform ...
@(show/submit! runtime :command {:op :instance/end :instance-id (:instance-id launch)})
;; Once the run record reports the take ended:
(def bundle (tracks/finish! capture))
@(tracks/store! runtime bundle)
(tracks/recordings runtime)
```

`:attached-to` contains the ID and start/end beats of the take in
`show/live-runs-record`. `finish!` can be retried if the instance is still
active. `(tracks/cancel! capture)` releases a recorder you armed and decided
to abandon. The same row and queue bounds apply. The run record confirms
completion even when its bounded history has already evicted the take. If the
signal queue refuses the ending frame, the recording reports that drop and
still excludes inputs that arrived after the take ended.

For capture-only playback, give the stored bundle to `rehearsal/run-take`
with the starting model and a passage that recreates the recorded launch,
instance identity and transport. Playback starts at that model's show time,
so the passage can describe a take that began later in the show. For example, the run-take test starts the
chorus wash in a normal runtime, records bass pitch and its gate closure,
then replays those inputs in a rehearsal after restoring the full show backup.
Live clip playback continues to use the run record's existing parameter moves.

## Replay a rhythmic recording on the beat grid

A capture-only rehearsal can read one recorded normalized audio feature or
stem level at the target tempo. Select the track and its beat window in
`:signal-grid` while supplying the existing recorded bundle with
`:signal-tracks`.

```clojure
(rehearsal/run-take target-passage
  {:signal-tracks bundle
   :signal-grid {:track-id "audio/kick-rms" :from 0 :to 4
                 :interpolation :hold :loop? true}})
```

The grid chooses the coarsest supported note division from 1/8, 1/12, 1/16,
1/24 and 1/32. A candidate keeps at most one attack in each cell and must fit
the onset quantisation bound (default `:max-error-beats 1/16`). The lane
keeps one peak per cell and holds across empty cells. Each detected attack
keeps its signed offset from the grid, so playback retains the recorded
groove. `:groove? false` places those attacks on the grid lines.

A lane can hold each value or interpolate linearly between ordinary cells.
In either mode, a marked attack starts at its offset. The loop repeats
`[from,to)`, so a pickup can land just before its wrapped downbeat. Without
a loop, playback holds the last recorded level after
that window. A transport stop holds the current beat, and playback resumes
from that beat. Inspect `[:signal-replay :grid]` for the chosen division,
measured pre-offset error, cells and offsets. The source bundle keeps its
recorded rows and hashes.

## Warp an expressive recording to another tempo

`:signal-warp` replays one recorded port or controller track (a pad
pressure, a fader ride, a sensor axis) at the take's tempo, following
strategy A of the [cross-rig ladder](research/native-agent/cross-rig.md)
(#886).

```clojure
(rehearsal/run-take target-passage
  {:signal-tracks bundle
   :signal-warp {:track-id "control/push-3/chorus-wash/level@push-3-rehearsal"}})
```

When every recorded tempo segment is within the ratio bound of the replay
tempo (`:ratio-bound`, default `[0.85 1.18]`), each sample is delivered on
the frame that resolves its recorded beat. Outside it, the lane splits
events from envelopes: the first sample and every rise of at least
`:onset-rise` of the track's range, or of its recorded span when it has
none (default 0.2), is an event placed on its
recorded beat, and the samples after it replay at their recorded spacing in
milliseconds until the next event. A kick's 150 ms decay stays 150 ms at
half tempo. `:strategy` takes `:warp` (inside the bound only) or
`:events-and-envelopes` instead of the ladder's choice.

Both paths advance with the transport beat, so a stop holds the value and
a resume does not catch up; envelope time accumulates at each frame's
tempo. A return to an earlier beat replays from there. The ladder decides
once, for the take's starting tempo. The decision (strategy, reason, ratio, recorded
and replay BPM, valid alternatives) is logged and returned under
`[:signal-replay :warp]`. `tolglow.signal-tracks.warp/prepare` and `due`
are the same lane outside a rehearsal.

## Recalibrate a substitute signal

When a translation substitutes a same-meaning signal (a kick stem's route
moved to the mix's kick band, #886), `tolglow.rig.signal-substitute` fits the
route again from recorded values of both signals over the same passage. The
substitute's 5th and 95th percentiles are lined up with where the original's
fell in the original source range, which gives the new `:source-range`. A
sparse signal with no spread there falls back to wider percentiles.
`confidence-floor` passes the same share of samples as the original's
`:min-confidence` did. Smoothing is kept, because it is the route's musical
response.

```clojure
(require '[tolglow.rig.signal-substitute :as substitute])
(def route' (substitute/recalibrate (assoc route :source "audio/kick-rms") stem-values mix-values))
(substitute/distance route stem-values route' mix-values)   ; EMD, 0–1 of the route output
```

On the club rehearsal passage, a kick stem route moved to a mix kick band
built from the same drums lands within 0.06 of the stem's destination
distribution, against 0.2 unrecalibrated (`signal-substitute-test`; a linear
or inverted route; a route quantised to a few steps lands nearer 0.1). The #670
passages carry no mix audio, so that band is built in the test. A recorded
passage with both signals replaces it.

## Stand in for a signal the target lacks

`tolglow.signal-tracks.stand-in` fits a seeded generator to a recorded
event track (onsets) or normalized level track, following strategy D of the
[cross-rig ladder](research/native-agent/cross-rig.md) (#886). The fit
keeps the pulse period (snapped to 1/4, 1/3, 1/2, 2/3, 1, 3/2, 2, 3 or 4
beats), its phase within the period, peak and floor levels, the decay to half
in beats and the peaks' variation. It needs three onsets.

```clojure
(def fit (stand-in/fit bundle {:track-id "audio/kick-rms" :seed 7}))
(update model :waveforms stand-in/publish fit)
(sources/bind model {:instance-id id :param :level
                     :binding {:type :lfo :waveform (stand-in/waveform-id fit)
                               :phase-reference :transport
                               :period {:beats (stand-in/cycle-beats fit)}
                               :from 0.0 :to 1.0}})
```

The waveform is one 48-point table cycle of a bar (twelve beats when the
period does not divide a bar), so each pulse starts on a point on the beat clock and a transport stop
holds it. One seed gives one table. Its `:source` is `{:type :stand-in
:track-id … :signal … :fit …}`. A bound stand-in's projected source carries
`:stand-in {:track-id … :signal …}`, and Studio's source trigger reads
"Stand-in" with the track it replaces.

A stand-in does not hear the music, so it would pulse through a breakdown.
Gate it with a coarse live signal: `:gate {}` on any waveform binding reads
the 0–1 show variable `:audio/energy` (or `:variable`), opens at `:open`
(0.25) and closes below `:close` (0.15), and fades the waveform to its
`:from` endpoint over `:fade-beats` (1) transport beats. The fade runs on
transport beats, so a stop holds it and play resumes without catching up. With
nothing published, or analyser features older than two seconds, the gate
stays open. The projected source carries
`:gate {:open? :gain :variable}`, and Studio's source trigger says when the
gate is resting it. The Push encoder strip (and its Studio mirror) reads
"Stand-in", or "Resting" while the gate is closed, with the replaced track in
the title (`:source-stand-in`, `:source-resting?` on the display row). The translation signal plan's `stand-in:gated:audio/energy`
binding is this gate.

```clojure
(sources/bind model {:instance-id id :param :level
                     :binding {:type :lfo :waveform (stand-in/waveform-id fit)
                               :phase-reference :transport
                               :period {:beats (stand-in/cycle-beats fit)}
                               :from 0.0 :to 1.0 :gate {:fade-beats 2}}})
```

## Replay a bounded gesture curve

Pass `:record-gestures? true` to `tracks/attach!` or `tracks/attach-run!` to
record numeric operator samples and cancellation values. The owner supplies
the canonical value of each accepted write before a later command can replace
it. The trace admits changed values from recognized human controller adapters.
Each row keeps the same position and recording-wide order as other signal rows.
The track also identifies the gesture and its owner at each gesture row.
Ordinary undo still records one transaction per completed edit.

```clojure
(require '[tolglow.signal-tracks.gesture-curve :as curve])

(def raw (tracks/bundle runtime "verse-signals"))
(def level (signal-tracks/track raw "control/push-3/verse-wash/level@push"))
(def bounded (curve/compact level 0.002))
(def replay (curve/replay-bundle raw bounded))
```

`curve/compact` compares each candidate line against the original sampled
values. It reports `:max-error` in the parameter's native units. A bounded
curve preserves the original row timestamps and order and stores fewer
continuous values when the tolerance allows. Integers, exact ratios, cancellations,
multiple writes at one timestamp and the endpoints of each section stay exact.
Use the derived bundle with rehearsal playback to compare against `raw`.
Show storage keeps the original bundle unless the operator explicitly replaces
it. Gesture recording currently covers scalar numbers and integers.

## Backups and sharing

Stored bundles live in the show model under
`[:extensions :tolglow.signal-tracks/store]`, at most 64 recordings and 1,024
tracks, each track kept once by hash. The store reserves up to 8 MiB of the
16 MiB show file for encoded signal data, including recording metadata. A put
must fit both the signal budget and the 16 MiB UTF-8 size limit for the complete
backup. A complete inline backup within the file limit can still be restored.
A removal always frees unreferenced tracks.

`store!` prepares immutable data on the submitting thread and returns a receipt.
An owner cycle queues the save check, which runs off the lighting thread. After
the check, an accepted receipt means the recording has been committed against
the current show. An edit or new frame can invalidate the check while it runs.
The worker retries against a fresh frame and returns a rejection if it cannot
establish that the full backup fits. Call `store!` outside a lighting tick.
Loading a complete show validates its track references and content hashes before
the restored model goes to the owner.

A sharing export is
separate and explicit: `signal-tracks/export-package` carries a recording's
description and only the tracks named in `:tracks`, listing the omitted ones.
Each audio-derived track it carries is listed under `:privacy` with
`:identifies-music? true`, since stem and feature tracks can identify the
piece of music they were recorded from.

## Existing version 1 recordings

Two historical writers both used version 1. Bundles from either writer
with portable immutable metadata can be submitted with `tracks/store!`
and retained in a full inline backup with their original rows and hashes. [Version 1 captures and owner replay results](https://github.com/tolgraven/tolglow/issues/885#issuecomment-7362657684)

| Writer | Stored replay position |
| --- | --- |
| Draft #971 | Beat. Equal-beat rows use source, track ID and row index. Original order between different tracks at the same beat is unavailable. |
| Recovered commit `03eb78d2` | A sequence, segment index and offset at the start of each row. Replay follows those positions. |

The recovered writer's full saves put references at
`[:extensions :tolglow.signal-tracks/recordings :recordings]` and write the
bundles separately to `<save-path>.signal-tracks/<bundle-sha256>.edn`.
Loading a named show from a local file resolves those references against
its sibling directory. A working or previous-session checkpoint can use a
persistent store selected in the host's `:recovery` options under
`:legacy-signal-track-directory`. A REPL caller can choose that store for a
local file explicitly.

```clojure
(require '[tolglow.show :as show])

@(show/load-show! runtime "/path/to/old.show")
@(show/load-show! runtime "/path/to/recovery.transit"
                  {:legacy-signal-track-directory "/path/to/archived/store"})
```

The `:signal-track-recovery` receipt reports the recovered recording IDs or
why the references were kept. Restore checks the recorded byte length,
bundle digest, recording ID and per-track hashes off the lighting owner.
Each sidecar has a 16 MiB read limit. The resulting inline store must fit
64 recordings, 1,024 unique tracks, the 8 MiB signal budget and the 16 MiB
complete backup limit. The owner adopts all recovered recordings with the
show, then the next save carries their rows inline.

A missing, damaged or oversized bundle leaves the show available with all
its original references and any existing inline recordings. The references
survive another save, and the archived files stay in place. Keep the archived
store or original backup alongside those references until recovery succeeds. Source-only
uploads can restore the show and summaries. The bundle bytes are required
to recover the rows. [Executable archived checkpoint fixture](https://github.com/tolgraven/tolglow/tree/41ddfadd6389b5214731f4919b9bb924dab48706)

## Verification

`tolglow.signal-tracks-test`, real show owner, captured output:

- The concert test compares all 512 output digests and frame records from
  a six-track take and its replay. Earlier runs of that test intermittently
  showed a one-frame difference. [Recorded concert investigation](https://github.com/tolgraven/tolglow/issues/885#issuecomment-7357920679)
- A selected ordinary run saves its signal attachment in a full show backup.
  The restored recording reproduces the captured wash, including its pitch
  release. An overlapping run of the same cue keeps its own parameter moves.
- A same-track rehearsal restores its recording and replays both writes on
  the same beat. The crossed-session test restores both version 1 samples
  and a version 2 recording, then submits their writes to fresh show owners.
- A counting stem source is read once per frame with recording on and off,
  the frame's waveform sampler runs as often, and the track holds each
  resolved value once, in order.
- A take with a two-second stop has the same rows at the same beats as
  without it; its replay matches the take frame for frame and never advances
  more than one frame's beats.
- A track bounded to 8 rows keeps the first 8, counts 12 dropped and is
  truncated.
- With the writer stalled and a 4-frame queue, 40 frames commit; refused
  frames are counted and mark the recording truncated.
- A stored bundle survives a show save and restore; a sharing package holds
  no track unless selected.

## Not yet

- Run-take signal capture is armed for a selected launch. Automatic capture
  of every run, signal-track replay from a Live clip and the command/frame
  recording of show replay (#856) remain separate integration work.
- Replay rebuilds stem levels, audio features and stem onset events. MIDI,
  automation and sensor ports are recorded but the rehearsal harness does not
  feed them back yet.
- Beat-only version 1 has no per-row segment or timing position for a
  stop or a return to an earlier beat.
- The substitute strategy (#886), and the
  per-grid summary's use there are later work. The warp's event envelopes
  replay the recorded samples; they do not use the route's own envelope.
