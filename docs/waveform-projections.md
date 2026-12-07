# Live signal and captured audio projections

`tolglow.waveforms` provides read-only data for the shared Studio/Push
widgets. Its two sources are deliberately explicit: a registered signal sampled
from current effect parameters, and measured incoming PCM. Neither executes an
effect, advances a controller, consumes randomness or reads a clock.

## Registered signal previews

`POST /api/waveforms/preview` accepts a live request:

```clojure
{:instance-id "0:1" :parameter :waveform
 :options {:samples 129 :cycles 1 :window 1/1024}}
```

The host captures one committed snapshot and resolves the instance's captured
definition/schema, ordered waveform choices and pinned versions. Parameter
bindings such as pulse duty `{:op :param :key :width}` use that instance's current
parameters. The same committed modulation overrides and response middleware are
applied in the same order as effect evaluation, using the captured private clock
for paused instances. A client cannot substitute live values through
`:context-params`. The optional client `:input-key` is only an invalidation hint.

Draft requests instead provide explicit `:selection`, `:context-params` and
`:options`; the previous `{:id :sine :options ...}` form remains available.
The actual numeric IR is lowered and compiled once per requested channel.
Two to 2,048 phase samples produce `:value`, `:slope`, `:angular-velocity` and
`:jagginess` rows with their units, derivative window and cycle range. The same
response includes `:preview-samples` for the compact widget and an `:identity`
containing show epoch, instance/definition/version, waveform revision and input
digests. A preview describes the selected registered signal; it is not a claim
to graph every downstream spatial fixture expression.

When the captured effect output has one identifiable musical phase, a live
preview also reports `:signal-timing`: the period in beats, the meter that
period was measured in and the sampled window in beats since the cycle began.
`:grid` holds the beat, bar and phrase lines for that window from
`tolglow.visualization.musical-grid`. The compact timeline's `:ticks` come from
the same projection on the transport, so their units follow the period. A draft
selection or an output without one musical phase has neither key.

The optional display cache retains at most 64 projections keyed by exact
immutable definitions, effective parameter values, registry and sample options.
The public digest is never used as the cache's correctness key. Changing only
the frame counter does not recompile an unchanged shape. Invalid expressions or
stale instances produce a visible unavailable/stale result rather than an
invented trace. Show definitions and runtime state remain untouched.

## Shared parameter sample

When the show owner commits a state, it records that state's parameter sample
in a side table beside it (`tolglow.waveforms/remember-frame!`), one slot per
running show, replaced on every commit and dropped when the show stops. The
committed state itself stays plain data. Nothing is resolved at commit. The
first consumer that asks for an instance's effective parameters resolves it
once, under a lock, and every other consumer of that committed state reads the
result. Those consumers are the Studio stream projection, the Push parameter
display, waveform previews, cue pad prediction and `show/parameter-sample`.
Under a reader lease the resolution reuses the owner's retained response
inputs, so nothing is evaluated again. Without a lease, or for a keyframed
instance whose inputs the owner never retains, the response chain is compiled
and run once per frame, not once per consumer.

A read uses the sample only when its snapshot carries the exact inputs it was
taken from: show, epoch, frame number, time, transport generation, responses,
transport, resolved overrides, frame error and the identical instance. A copy
that only adds fields, such as the Push view's runtime ID, shares it. A copy
that changes any of those inputs resolves independently, as before.
`resolved-inputs` with any middleware other than the standard render and
monitor chains also resolves independently. A failing response chain is kept
for that frame as data; an `Error` or other `Throwable` that escapes it is
rethrown to its reader and not kept, so the next reader resolves again.

`(waveforms/frame-parameters snapshot)` projects the whole sample: its
identity and, in launch order, each running instance's `:instance-id`,
`:definition-version`, effective `:params`, `:response-values`, or `:error`
when the chain fails. Waveform sources and random controllers are not part of
this resolution: the owner samples them once per frame and commits them as
`:resolved-param-overrides`, which the sample merges before responses.

## Captured PCM waveform

The existing JavaSound capture worker decodes each signed-16 PCM block once.
That same mono array feeds analysis and a bounded streaming summary. Capture
passes mono through and averages the left and right channels of stereo by
default. An explicit one-based `:input-channel` reads just that channel from
each interleaved frame.
No raw sample array is retained in a model, browser snapshot or saved show file.

Default history is 256 columns of 20 ms, about 5.12 seconds. A column contains
measured minimum, maximum, RMS, low/mid/high band RMS and sample/time bounds.
Continuous 200 Hz and 2 kHz one-pole crossovers split the signal for the
Rekordbox/CDJ-inspired color rendering. These are frequency-energy channels,
not inferred mood or instrument labels. The frontend owns the palette.

Incomplete columns remain explicitly partial; their data carries into the next
block. Source/format changes, known lost frames, suspected overflow or a time
discontinuity reset history and filters and increment generation. Missing time
is never filled with synthetic sound. Invalid timing suppresses beat markers.
Valid markers derive from the supplied authoritative transport anchor, BPM and
meter, including fractional quarter-note bar lengths such as 7/8. Markers retain
source/epoch provenance; there is no free-running invented beat detector here.

`GET /api/audio` exposes `:waveform` after the first captured block. The inert
`audio/waveform` getter returns an empty `:available? false` shape before capture:

```clojure
{:bins [{:min -0.6 :max 0.7 :rms 0.4
         :bands {:low 0.3 :mid 0.2 :high 0.1}}]
 :duration-ms 20 :sample-rate 48000 :channels 2 :mix :mono-average
 :source-id "owned-capture-run" :generation 1 :sample-end 960
 :start-time-ms 0 :end-time-ms 20 :timing-valid? true :available? true
 :beat-markers [{:offset-ms 0 :beat 0 :bar? true :source :link :epoch 2}]}
```

With a selected channel, the projection reports `:mix :selected-channel`
and `:input-channel`, while `:channels` gives the physical stream width.

Stopping capture preserves the last measured history, while the audio status
reports that capture has stopped. Starting a new capture clears it before
opening the source. Device acquisition remains an explicit existing operation.

The capture worker also summarizes each block into a second, coarser history
for the [musical timeline](timeline.md): 512 columns of 60 ms, about 30
seconds, with the same column and beat-marker shape. Read it with
`(tolglow.audio.capture/history-waveform manager)`. It is kept beside the public
status, so `GET /api/audio` and the Connections stream do not carry it.

## Push capture worker

Push views now carry show epoch, frame number, instance ID and captured definition
version. The frame counter allows audio/modulation refresh even when base knobs
have not changed. The existing display queue coalesces to one pending view;
its capture worker calls an optional `:project!` immediately before browser
capture. When supplied, it re-projects the last immutable view at the bounded
display cadence even without a new model view, so audio keeps moving while the
lighting evaluator is busy. Transports without a projector remain event-driven.
Projection never runs on the effect/render or MIDI caller thread.

`project-display` adds actual base/effective values, generated waveform samples,
and top-level `:audio-waveform`. It also adds the transport `:musical-timing`
(meter, and bar and phrase origins when the transport has them), a previewed
selector's `:signal-timing` and a driven encoder's `:source-period-beats`, the
inputs of the display's musical grid. Audio columns are reduced to at most 128 for the
existing bounded IPC message, retaining extrema and sample-weighted RMS.
`:display-mode` follows `[:settings :controllers :push-display :mode]`, with
`:parameters` as default and `:audio` explicit. Both views consume the same data.
No display component opens an input, polls the show independently, or owns a
second lighting clock. Physical Push/iPad evidence remains a separate gate.

## Verification

The focused waveform suite passed **11 tests / 86 assertions**, including a
sample-by-sample comparison with the real effect compiler, authoritative live
inputs, modulation and response/private-clock behavior, bounded exact cache,
measured frequency dominance, partial blocks/gaps, fractional-bar markers,
actual injected PCM capture, stereo cancellation, real Push view projection
on the display worker and a real Ring/owner parameter-edit workflow. Captured
clock bindings invalidate the preview cache without advancing effects. The
post-layout gate ran from `src/tolglow/`; stopped external clocks suppress beat
markers and delayed Push capture refreshes base/effective values coherently.
The earlier combined waveform/audio/display run passed
**27 tests / 193 assertions**, before the compact-audio, Ring and clock additions.
These counts overlap; they must not be added as independent coverage.

The final waveform/display gate passed **17 tests / 118 assertions**, including
the additional cadence regression: a single submitted Push view receives new
captured audio on a later display cycle without another model-view submission.
Existing capture failure, cleanup, coalescing and real process-protocol tests
also passed after the worker change.

Browser mounting, actual capture screenshots and the complete host/device
connection workflow are coordinated separately. Injected PCM and headless
display transport tests establish software behavior, not physical audio or
controller verification.

The retained [summary benchmark](https://github.com/tolgraven/tolglow/blob/72284ace9c217dcec0c7e29d70b2cfe8816d46aa/docs/benchmarks/2026-11-21-audio-waveform.edn)
measured 1,000 blocks after 200 warmups: 48 kHz, 480 samples/block and a 256-column
history. Summary plus immutable view median/p99 were **0.080/0.284 ms**, maximum
**1.045 ms**, on Clojure 1.12.7 and Java 21.0.13. The
[harness](../dev/bench-scripts/audio-waveform-bench.clj) excludes device capture, decode,
the existing analyzer, scheduling, JSON/HTTP, Push IPC and browser rendering.
This stage result is not a complete audio or lighting deadline guarantee.
