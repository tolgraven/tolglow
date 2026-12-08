# Perform with the energy autopilot

The autopilot takes two targets. **Brightness** is the fraction of the selected fixtures’ calibrated full-white light currently visible. **Visual activity** describes how busy that light looks, including flashing, coverage, lit movement and strobe rate. You can play cues alongside it. A hard [lighting budget](group-lighting-scenes.md) still sets the final wattage and source-count limits.

## Start with a two-bar look

In Studio’s **Energy autopilot** panel, choose the rig, a group, a cue page or explicit fixtures. A page covers the fixtures that its registered lighting cues can address. Code and show-control cues stay out of the candidate pool.

```clojure
(require '[tolglow.show :as show])

(show/submit! runtime :settings
  {:scope :autopilot
   :values {:enabled? true :scope {:group-id :front}
            :targets {:brightness 0.5 :activity 0.4}
            :window {:bars 2} :interval {:beats 1/2}
            :strategy :gradual :step 0.08 :tolerance 0.025
            :rotate? true :seed 41 :standby-level 0.02
            :preference :parameters :max-gain 2.0}})
```

The show measures the final light on every advancing frame. In this example it makes a decision every half-beat using two bars of history. A fixture at full brightness for half a beat in a four-beat bar averages one eighth. Closed shutters, zero alpha and the dark portion of an LFO all count toward the average. Use `:window {:ms 3000}` for a three-second window independent of tempo.

When the look is too bright, the conductor can take fixtures to standby and rotate which heads stay fully lit. When it is too dark it can raise gains, edit a suitable input or bring in another look. Changes already made are accounted for while the window catches up. Use `:instant` to request a full correction at the next decision, or `:gradual` to limit each correction by `:step`. `:tolerance` defines the target band. `:overshoot` allows a larger fixture to exceed the predicted target by the specified fraction when choosing a subset. Instant flashes can exceed a rolling target. Physical brightness, shutter state and the hard output caps determine what the rig can deliver.

| Preference | What changes |
| --- | --- |
| `:parameters` | Favor a compatible parameter on a conductor-owned cue or a reversible gain adjustment. |
| `:cues` | Launch eligible registered cues or retire earlier conductor-owned looks. |
| `:generate` | Create a transient declarative effect for the selected heads and run it once. |
| `:author` | Ask the configured show agent for a transient declarative effect. The provider works off the render thread and receives a single effect proposal tool. The show validates the result against the scope and current session. |

Use `:duration {:bars 1}` to set the length of a new temporary look. Disabling the conductor releases its controls and ends its owned instances. Human-owned cues remain playable. To use a pad as the switch, configure `:enabled? false :enable-cue :conduct` and launch that cue. The conductor runs for the lifetime of the cue. An effect marked `:show-control? true` can have empty `:outputs {}` for this purpose.

You can also ask show chat to start the conductor, for example “Keep front brightness near half, follow audio energy for visual activity, and reconsider every half-beat.” The agent uses `configure_energy_autopilot` to submit the same validated settings. Ask what the room is doing and `inspect_lighting` returns requested targets, effective targets and the two rolling measurements.

## Read the result

```clojure
(select-keys (:autopilot (show/snapshot runtime))
             [:requested-targets :targets :statistics :decision :last-action])
```

Each axis reports `:instant`, time-weighted `:mean`, `:min`, `:max`, `:stddev`, `:lit-fraction` and `:target-hit-fraction`. Its ten-bin `:histogram` records the fraction of observed song time spent at each range. For visual activity, `:lit-fraction` describes time above zero activity. `:coverage` tells you how much of the requested window has been observed. These readings are available to subscribers and effects under `:lighting/autopilot` in the show variables. Finite history bins keep memory bounded. At a fractional boundary in a full window, the oldest bin is prorated. A manual blackout while transport is playing counts as dark time and holds new conductor actions. Transport pause freezes elapsed musical history.

When new cues stop raising an axis, the conductor stops launching them for that axis. This happens when the rig is at its physical limit or the target is out of reach, for example asking brightness 1.0 of heads that measure 0.07. The conductor reads the axis's rolling `:mean` as each statistics window closes. Two windows in which conductor-launched (or generated, or authored) looks don't lift it more than `:tolerance` above the readings from before those windows start a hold of 2 windows. After that it probes: one more flat window starts the next hold, judged against every reading of the episode, and each repeated stall doubles it, up to 8 windows. A mean that wobbles by less than `:tolerance` therefore still backs off; a wider wobble reads as movement, so raise `:tolerance` for such a rig. A target that keeps moving does not reset the count either, since a rig that stalled at one level stalls there for any higher target. Reaching the target ends the hold at once. The mean falling more than `:tolerance` below the lowest reading, seen at a window close, ends the hold or restarts the count (room was freed); the doubling is kept. A changed window length or rig starts over, like pending corrections. Gain adjustments and retiring continue throughout. While an axis holds, `:decision` carries `:held {axis {:windows-left n :level l :target t :message "…"}}`, and Studio shows the message under the meters.

To ease into a new target, set `:target-response {:attack {:beats 2} :release {:ms 250}}`. Both axes start from the last measured level in their scope. Studio shows the requested and effective targets during the transition. Limits and cue choices follow the effective target on each decision tick. Use `{:blend 0.1}` for a stage that closes a tenth of the remaining gap per distinct running frame. The separate output response controls how the light itself rises or fades. While the transport is stopped the conductor makes no decisions and the transition holds; both resume on play from where they were, including a millisecond `:interval` ([transport stop](clock-domains.md#transport-stop)).

## Drive the targets

A numeric setting accepts a constant or a signal wherever Studio presents a binding editor. Use the existing `:audio/energy` signal to follow music. Set `:phase-reference :transport` to follow the shared beat and current meter, or `:phase-reference :launch` to measure from the cue or policy activation using its captured meter. Named oscillators can share a transport phase. Older `:phase :global` and `:phase :local` settings remain valid, including periods in milliseconds; a millisecond period stands still while the transport is stopped ([transport stop](clock-domains.md#transport-stop)). A cue can expose its numeric controls to other bindings via `{:cue-id :wash :param :level :default 0.3}`.

```clojure
(show/submit! runtime :settings
  {:scope :autopilot
   :values {:signals {:swell {:waveform :sine :period {:bars 4} :phase-reference :transport
                              :range [0.15 {:variable [:audio/energy] :default 0.6}]}}
            :targets {:brightness {:signal :swell}
                      :activity {:variable [:audio/energy] :default 0.25}}}})
```

Stack signals with expressions such as `{:op :mix :args [{:signal :swell} 0.5 0.25]}`. Tempo-synchronized sample-and-hold uses `{:random {:seed 97 :distribution :triangular} :period {:beats 1/2} :range [0.2 1.5]}`. Use that as a spill radius or as one input to another signal. The host resolves `:radius`, `:spill`, gains and whitening amounts once per frame, before rendering. `tolglow.autopilot-host-test/seeded-lfo-and-random-signals-drive-spill-radius-and-strength-per-frame` checks the strip output against those resolved values on every frame. It also checks that a seed replays the same sequence. Signal parameters and range endpoints may themselves be modulated.

## Overdrive and whiten highlights

A gain of two can bring an effect authored at 0.6 past full scale. HDR carries the excess through composition before DMX packing. Source whitening moves colored highlights toward white. Neighbor whitening controls the tint received by nearby heads and strip pixels. These controls also work with the conductor disabled.

```clojure
(show/submit! runtime :settings
  {:scope :hdr
   :values {:enabled? true :scope {:group-id :strip}
            :cue-gains {:chase {:cue-id :chase :param :drive :default 1}}
            :max-excess 1.0 :white-mix 1.0
            :spill 1.0 :spill-white-mix 1.0
            :radius 1.0 :falloff :linear}})
```

At 1.21, a channel has 0.21 of excess. Halfway to the edge of a linear spill radius, a receiver gets up to 0.105 before its own color mix, master and caps. Measure fixture positions in metres. Choose `:linear`, `:smoothstep` or `:quadratic` falloff, or author a curve as `[distance-fraction weight]` control points. For example, `[[0 1] [0.3 1] [0.6 0.8] [1 0]]` holds full spill out to 0.3 of the radius and then fades. Distance fractions run from 0 to 1 in increasing order, and each weight is between zero and one. The curve is show data, so it saves, exports and replays like the other settings. Studio keeps an authored curve selected. After you pick a preset, **Restore authored curve** brings back the saved curve until you apply. Exact ratio points such as `1/3` travel to Studio and back as typed fractions. Studio edits the points too: **Edit as a curve** starts from the selected preset's response, and each point's distance and weight can be typed (fractions such as `1/4` work). Interior points can be added or removed. The end distances stay at 0 and 1. Studio refuses a curve the renderer would refuse and names the rule it breaks. **Apply** sends the curve through the same settings command the REPL uses. [Afterglow curve contract](https://github.com/tolgraven/afterglow/blob/master/doc/architecture/highlight-spill.md) Spill is single-pass, so a receiving pixel does not start another halo. With explicit HDR enabled, the default whitening amounts are one and neighbor spill starts at zero. To keep the authored tint at the source or receiver, set its whitening amount to zero. The direct Afterglow renderer uses these same whitening defaults for nonempty HDR options. An explicit empty `:hdr {}` requests a neutral clamp for metering.

Put the same controls under the conductor’s `:hdr` entry to couple highlight behavior to that performance. When standalone HDR is enabled, it supplies the highlight treatment. The conductor still controls its selected sources. Fade overlapping effects with opacity. Use emission gain for a brighter contribution from the same effect. The normal `:instance/gain-set` command also accepts a per-instance gain.

[Output attack, release and per-frame blending](output-response.md) · [Brightness matching and hard budgets](group-lighting-scenes.md)
