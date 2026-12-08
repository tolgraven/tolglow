# Musical timeline

The timeline shows what has just happened in a show and what is about to
happen, on the transport's beat clock. Now is fixed at the centre. The left
half has played and the right half is upcoming. Studio draws it in **Perform**,
and the REPL reads the same data. Issue
[#646](https://github.com/tolgraven/tolglow/issues/646) tracks this work.

[Beat-clock scheduling](scheduler.md) · [Captured audio projection](waveform-projections.md) ·
[REPL and Studio parity](repl-studio-parity.md) · [Source](../src/tolglow/timeline.clj)

## Read it from the REPL

```clojure
(require '[tolglow.show :as show])

(def view (show/timeline runtime {:bars 4}))   ; four bars on each side of the playhead

(show/timeline runtime {:bars 400})            ; a long window in absolute bars
(show/timeline runtime {:phrases 256})         ; follows the current transport meter

(:position view)                               ; => {:bar 32 :beat 2.25 :phrase 8}
(map (juxt :event-id :state :beat) (:events view))
(map (juxt :event-id :state :start-beat :end-beat :curve) (:ramps view))
(get-in view [:sections :items])
(:meters view)
```

Studio leases `[:timeline/view {:follow? true}]` over the state stream. The
following view carries the selected `:request` in bars or phrases and the
resolved `:window`. The no-options REPL read follows the same selection.
Explicit `[:timeline/view {:bars n}]` and `[:timeline/view {:phrases n}]`
queries use their requested window and accept any positive 32-bit count.

```clojure
(show/submit! runtime {:op :timeline/zoom :steps 1
                       :source {:adapter :repl :session-id "repl"}})
(show/timeline runtime)
```

A positive step zooms in, and a negative step zooms out. Larger counts move by
multiple stops and stop at either end of the meter-aware scale. The show owner
commits the window for every following viewer. A runtime starts at eight bars
per side unless its `:timeline-window` option supplies another starting window.
The selection survives show restarts and restores in that runtime. It is an
operator preference, so show exports omit it.

The stream worker projects each committed sample while the timeline is
mounted. This work stays off the lighting deadline and does not evaluate an
effect, waveform or clock.

Positions are **zero-based** transport coordinates, as in the scheduler's `:at`:
`{:bar 64 :beat 2}` is beat 258 in 4/4. Each event, ramp and section carries
its position, so a display does not turn beats into bars itself.

## What the projection contains

```clojure
{:version 1
 :beat 130.25 :bpm 124.0 :playing? true :time-ms 63024.2 :epoch 0
 :position {:bar 32 :beat 2.25 :phrase 8}
 :meter {:beats-per-bar 4 :bars-per-phrase 4}
 :window {:bars 8 :past-beats 32.0 :future-beats 32.0 :from-beat 92.0 :to-beat 168.0}
 :grid {:lines [{:beat 128.0 :kind :phrase :bar 32 :phrase 8}
                {:beat 129.0 :kind :beat}
                {:beat 132.0 :kind :bar :bar 33} ...]}
 :events [{:event-id "wash" :state :fired :beat 128.0 :due-beat 128.0 :at-beat 128.0
           :op :cue/launch :category :cue :title "Wash in" :position {:bar 32 :beat 0.0 :phrase 8}
           :source {:adapter :agent :session-id "run-7"} :cancellable? false ...}
          {:event-id "drop" :state :pending :beat 144.0 :origin :scheduled :cancellable? true ...}]
 :ramps [{:event-id "swell" :state :running :start-beat 128.0 :end-beat 160.0 :unit :beats
          :from 0.2 :to 0.8 :curve :ease-in-out :shape [0.0 0.0078 0.0313 ... 1.0]
          :destination {:target :param :instance-id "0:3" :param :level} :cancellable? true ...}]
 :sections {:items [{:source :causal :state :confirmed :start-beat 112.0 :open? true
                     :label "Bass change" :confidence 0.76 ...}
                    {:source :reference :state :predicted :start-beat 144.0 :end-beat 176.0
                     :label "B" :confidence 0.7 ...}]
            :match {:status :locked :reference {:id ... :version ...} :confirmations 3}}
 :audio {:available? true :timing-valid? true :column-ms 60.0
         :legend [:start-beat :end-beat :min :max :rms :low :mid :high]
         :columns {1050 [130.12 130.24 -0.41 0.44 0.17 0.16 0.05 0.02] ...}
         :reference {:available? false :reason :no-reference-waveform}}
 :meters [{:id :rms :label "RMS" :available? true :value 0.17 :peak 0.44 :dbfs -15.1}
          {:id :energy-now :label "Now" :available? true :value 0.53 :relative 1.06 :class :typical}
          {:id :audio/energy :label "Energy" :available? true :value 0.21}
          {:id :brightness :label "Light" :available? true :value 0.29 ...}
          {:id :activity :label "Activity" :available? true :value 0.07 ...}]
 :feel nil}
```

**Window.** `:past-beats` and `:future-beats` are the visible span. The listed
events, ramps, sections and grid lines cover that span plus one bar on each
side, snapped to bars, so those lists change at a bar crossing or when the
schedule itself changes. `:beat`, `:time-ms`, the meters and the newest audio
columns change every frame.

**Grid.** Beat, bar and phrase lines counted from beat zero in the transport
meter, the origin the scheduler uses. A 7/8 bar is 3.5 quarter-note beats. Above
16 bars a side the projection lists bars and phrases only. At longer scales
it generates progressively fewer aligned marks, retaining their original bar
and phrase numbers. Events keep their scheduled beats at every zoom level.

**Events.** Each entry of the [schedule projection](scheduler.md#projection)
appears once. A pending event sits at its due beat. An outcome (`:fired`,
`:rejected`, `:missed` or `:cancelled`) sits at the beat it happened at. A
loop or seek moves that beat with the transport, so an outcome stays as far
behind now as it was.
Pending subscriber steps are listed with `:origin :subscriber` and
`:cancellable? false`, because `:schedule/cancel` matches scheduled events.

**Ramps.** A ramp is a span, not a point. A scheduled `:param/ramp` is
`:pending` from its due beat for its planned length. A running ramp spans the
beats the owner started it at and will end it at. A finished ramp stays as
`:completed` or `:cancelled`, with `:stopped-beat` where it was stopped.
`:shape` is 17 samples of the owner's easing function at even progress, so a
display draws the same curve without its own easing code. A cancelled ramp
uses the elapsed part of those samples. `:stopped-value` records the value the
owner held on Stop or passed to a superseding ramp, with `:stopped-level`
expressing it along `:from` → `:to` when those values have a direction. When
there is no recorded value, the projection samples the curve at the exact
stop on its own clock. Older history can lack the inputs for that sample.
Studio then interpolates between the available samples. A ramp that took over
a running ramp's velocity (`:handover`, see [scheduler](scheduler.md)) is
sampled through the owner instead: each sample is its value, constrained by
the destination's bounds as the output is, placed along `:from` → `:to` (its
projection on that direction for a colour or vector). It can leave `[0, 1]`
where the carried velocity swings past `:from`. Such a ramp to its own
position (`:from` equal to `:to`) has no direction to place samples on and no
:shape`. Recent outcomes retain the destination type and bounds so the timeline
can still sample their constrained shapes after the destination disappears or
the show is restored. The current beat gives progress inside
the span. An `:ms` ramp runs on the owner's millisecond clock. Studio estimates
the running span in beats at the current tempo, and the ramp carries
`:remaining-ms`. For a cancellation the estimate is anchored to the recorded
stop beat and uses the tempo at that stop when available. That estimate may
differ from the beat where the ramp started if tempo changed during it.

**Sections.** Confirmed changes from the causal section analyzer are kept as a
bounded history in `[:variables :audio :sections]`. Each runs to the next
boundary, and the newest is `:open?`. A boundary is the start of an analyzer
window on the transport beat grid, so it lands on the beat the music changed
on at any tempo, including across a tempo change. The analyzer measures bass
pitch over a fixed 160 ms window that ends before each 10 ms hop. It places
that evidence at the window's centre, converted to a beat through the tempo the
transport had then, not at the hop's end. Without that, the delay covered a
different share of each half-beat slot at each tempo: after a 120 → 96 BPM
step a boundary could be confirmed one window late, and at 180 BPM none was
confirmed ([#805](https://github.com/tolgraven/tolglow/issues/805)). When a section reference is attached and
its lock holds, the matched recording's sections are placed through the lock's
position and rate and the transport tempo. Sections are `:matched` behind now
and `:predicted` ahead. A known loop or cut clips the sections to its playback
endpoint. `:match` reports the lock status. When the lock breaks, the reference
sections are gone on the next frame.

**Audio.** Captured columns from the capture worker's 30-second history, each
placed by the beats the transport reported while that audio arrived. Columns are
keyed by a stable number, so a state-stream delta carries only new audio. A
stopped transport gives new audio no beat, and it is not placed. Capture with
invalid timing is reported and not placed.

A local recording scanned with `track-profile/analyze-file` also supplies an
optional band-coloured waveform. Studio draws it at lower opacity ahead of
now and displays the matcher's latest score. The REPL reads the same forecast
at `[:audio :reference]`, including `:confidence` and `:columns` keyed by recording bin.
Each row contains minimum, maximum, RMS and low/mid/high RMS. Its start beat
is `:origin-beat + index × :beats-per-bin` from `:placement`, clipped to
`[:from-beat, :to-beat]`. Small match corrections move that grid without
resending the audio samples. Each zoom uses up to 256 columns and preserves brief
peaks. A known playback boundary or the end of the file clips the preview.
A seek, loop, ambiguous match or expired observation clears it. Studio also
expires the drawing if the stream falls silent. The visual forecast beyond
the matcher's short action lookahead never authorizes scheduling. Section-only
profiles continue to work and gain a waveform when the local file is rescanned.

**Meters.** `:rms` and `:energy-now` come from the audio analyzer's latest
features, `:audio/energy` is the public energy signal, and `:brightness` and
`:activity` are the light and activity budgets: the conductor's rolling
statistics and targets when it runs, otherwise the measured scene. Audio
features older than two seconds are `:available? false` with no value.

**Feel.** The active [track-feel personality](personalities.md): the
`:active` entry of `(:personalities (show/snapshot runtime))`, `nil` when no
feel is chosen. Select one in Perform's **Track feel** row or with
`(show/submit! runtime :personality {:op :select :id :squares})`, and the slot
follows on the next frame. It reads that entry as data: `:id`, `:name` (or a
`:label`), the icon as SVG text under `:icon` (or `:icon-svg`, or a data URI
under `:icon` / `:icon-url`), and the palette. Palette entries become CSS
colours here, not in the browser: `[r g b]` in 0..1 becomes `#rrggbb`, a
gradient or split shows its first colour, and a string passes through only as
colour text (hex or a colour function). An image URL must be a data URI, so
the slot never makes Studio fetch anything. Other keys (forms, motion,
concurrency) are dropped, and nothing drawable gives `nil`.

## The Studio panel

Open **Perform**. The **Timeline** panel sits above the cue grid and the Room.

- **Lanes**, top to bottom: **Events**, **Audio**, **Sections** and **Grid**.
  Select a lane's name to collapse it.
- **Zoom** by spreading two fingers over the lanes to move closer, or pinching them
  together for a wider view. On a trackpad, position the pointer over the lanes
  before pinching. While the timeline reconnects, a fresh pinch can magnify the
  page. If your fingers were already on the touchscreen when the connection
  dropped, lift both fingers and start a new gesture. The header **+** and **−**
  use the same levels from ±1 bar to ±256 phrases around the playhead. The
  default is ±8 bars. A phrase window follows the show meter when the number of
  bars per phrase changes. Turn the mapped Push encoder clockwise to zoom in or
  counterclockwise to zoom out.
  [Push 2 and Push 3 encoder mappings](repl-studio-parity.md#zoom-the-timeline-from-push)
- **Events** are icons coloured by action category. Overlapping events take
  separate lines, up to six. When those are full (a dense stretch, a narrow
  screen), an event drops its caption and may cover a neighbour's caption,
  which is shortened. In a wide overview, a count on the last line opens a
  picker for overlapping events and ramps. Choose an item for its details
  and the usual cancel or stop action. Fired events are dimmed, a rejected
  event is red and a cancelled or missed one is dashed.
- **Ramps** are bars from start to end with the easing curve inside. The part
  left of now is filled to show progress. A cancelled bar and its curve end
  at the stop beat. Short bars still have 44 pixels of touch width.
- Select an event or ramp to see what it does, where it sits, who posted it and
  its outcome. **Cancel event** and **Stop ramp** submit
  `{:op :schedule/cancel :event-ids [id]}`, the command behind
  `(show/cancel-events! runtime {:event-ids [id]})`.
- **Drag a cue pad onto the timeline** to schedule it. Press a pad and drag:
  a chip follows the pointer and, over the lanes, a marker snaps to the
  nearest beat (a bar or a phrase when zoomed out, so a step stays wide
  enough to aim at) and names the position, such as "bar 40 · beat 0 · in
  4.9 bars". A cue with a length shows its span. Drop ahead of now and Studio
  posts `{:op :schedule/post :events [{:op :cue/launch :cue-id id :at {:beat b}
  :launch …}]}`, the command behind `(show/post-events! runtime [...])`: a
  one-shot of the cue's own length, or `:persistent` (runs until stopped) for a
  cue without one. A step inside the next 350 ms is skipped, which covers the
  displayed playhead's lag and the command's trip; if the owner still finds
  the position passed, Studio shows its refusal. Behind now the marker turns red, reads
  "Past" and the drop posts nothing. Hold-to-play pads (blackouts, flashes)
  fire on press and do not drag, nor does any pad while the grid's launch
  mode is **Hold** or in grid edit mode. On touch, hold
  the pad for a quarter second before moving; a quicker swipe scrolls.
- **Drag a scheduled event** along the lanes to move it
  (`{:op :schedule/move :event-id id :at {:beat b}}`), or off the timeline to
  cancel it. It moves by how far you drag it, wherever you grabbed it. With
  the event focused, **Alt+←/→** moves it by one snap step and **Delete**
  cancels it. Only pending events posted through the scheduler
  move; subscriber steps and ramps do not.
- **Meters** stand beside the lanes, with the feel slot above them.

Studio only maps beats to pixels. Between committed frames it moves the
playhead in a straight line from where it is to the latest committed beat, over
one frame period, as the Room does for fixture values. It never runs ahead of a
committed sample. A pause, seek, loop or new show epoch snaps. Each lane
renders its items together with the slide that puts the playhead under the
centre line, so a zoom or resize never paints new positions under the old
slide. After a zoom the previous window stays on screen until the first sample
of the new one arrives. The playhead holds at the last sample meanwhile, so an
event that has fired is never drawn as scheduled behind now.

## Check it with the synthetic show

```sh
npm run studio:build
lein run -m tolglow.qa.timeline 4191 target/timeline-qa/control
node dev/studio/timeline-browser-qa.mjs http://127.0.0.1:4191 target/timeline-qa/out target/timeline-qa/control
```

The recording step uses Chrome's screencast and the system ffmpeg
(`/opt/homebrew/bin/ffmpeg`, or `FFMPEG_PATH`) to write `timeline.mp4`.

`tolglow.qa.timeline` is a preview-only show. It runs the real owner,
scheduler, capture worker and section analyzer on generated PCM that follows
the transport, posts a phrase of events and ramps every eight bars and simulates
a recording match. The simulated recording lasts four hours at 120 BPM. Its
matches carry that end as `:until-position-ms`. After the end the lock reports
"No match · playback-boundary" and no section is predicted, so the browser
check needs a host younger than that. The browser script asserts the layout and behaviour in
headless Chrome and writes stills, a recording and `report.json`. Create
`stop` in the control directory to end the show. Headless desktop Chrome is not
evidence for a foreground display or for iPad Safari.

`node dev/studio/timeline-drop-qa.mjs http://127.0.0.1:4191 target/drop-qa/out`
against the same host drags a cue pad ahead of now and behind it, moves the
scheduled event by dragging and with Alt+→, and drags it off to cancel, with
stills of each drag in progress.

## Remaining gaps

- **After a loop or backward seek**, audio is placed from the new position
  only. Recent outcomes move with the transport and stay behind now
  ([scheduler](scheduler.md#projection)).
- **Authoring** on the timeline covers cue launches dragged from the pad grid
  and moving or cancelling pending events. Ramps, parameter sets and other
  actions are still posted from the REPL, an agent or a reactive action.
- **Dragging on a phone.** The cue grid sits below the timeline and the page
  does not scroll during a drag, so both must be on screen.
- The zoom, collapsed lanes and selection are not saved with the UI preferences.
- Push does not draw the timeline. Its pages can read the same projection.
- **Fast bass lines.** A 160 ms pitch window that straddles a note change
  yields no confident pitch. At 180 BPM a half-beat slot is 167 ms, so a bass
  note change on every beat leaves about half of the following slot without
  pitch. The detector needs 45% per slot, so such a window can fail to qualify
  and a boundary is then confirmed one window or more late. The section tempo
  test passes at 70 and 180 BPM with the synthetic show's music; real material
  at those tempos is not measured.
- **The last half-beat of each window is sampled short.** A window is
  described on the hop that crosses its end, when pitch heard in its last
  80–130 ms has not arrived yet. That evidence is dropped, so the last slot's
  notes come from its first part. Over a 2-beat window the slots get about
  44, 44, 40 and 35 pitch observations at 70 BPM, 28, 24, 24 and 16 at 120 BPM,
  and 16, 16, 16 and 8 at 180 BPM. A short pickup note at the very end of a
  window is therefore partly missed, more at fast tempos. Waiting for that
  evidence would delay every confirmation by 80–130 ms. With 2- or 4-beat
  windows in 4/4, a change on a bar line is confirmed exactly on a later bar
  line. The delay would move each such pattern decision made `:on :bar` to
  the following bar, two seconds later at 120 BPM.
