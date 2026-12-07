(ns tolglow.signals.envelope
  "An ADSR shape across one waveform cycle (#474): rise over :attack, fall to
  :sustain over :decay, hold, then fall to zero over the final :release. All
  four are fractions of the cycle, so the shape follows the binding's musical
  period like any other waveform."
  (:require [tolglow.effects :as fx]))

(def ^:private phase {:op :fract :args [(fx/param :signal/phase)]})

(def ^:private shortest
  "Smallest stage width used as a divisor. A zero-width stage becomes a step;
  a normal binary32 value keeps the reciprocal finite on a GPU."
  1.0e-6)

(defn- ramp
  "0 before `start`, 1 after `start + width`, linear between."
  [start width]
  (fx/clamp (fx/divide (fx/subtract phase start) {:op :max :args [(fx/expression width) (fx/expression shortest)]})))

(def expression
  (let [attack (fx/clamp (fx/param :attack))
        decay (fx/clamp (fx/param :decay))
        sustain (fx/clamp (fx/param :sustain))
        release (fx/clamp (fx/param :release))
        rise (ramp 0.0 attack)
        fall (ramp attack decay)
        held (fx/subtract rise (fx/multiply (fx/subtract 1.0 sustain) fall))
        out (ramp (fx/subtract 1.0 release) release)]
    (fx/multiply held (fx/subtract 1.0 out))))

(defn- stage [default label]
  (fx/parameter default {:bounds [0.0 1.0] :semantic/unit :ratio :label label}))

(def adsr
  {:id :adsr :version 1 :name "ADSR" :category :angular :range [0.0 1.0]
   :params {:attack (stage 0.1 "Attack") :decay (stage 0.2 "Decay")
            :sustain (stage 0.6 "Sustain level") :release (stage 0.3 "Release")}
   :expression expression
   ;; The cycle wraps from the release's end into the attack: a jump when
   ;; either stage has zero width.
   :discontinuities [{:channel :value :phase 0.0 :when {:attack 0.0}}
                     {:channel :value :phase 0.0 :when {:release 0.0}}
                     {:channel :slope :phase 0.0}
                     {:channel :slope :phase-param :attack}]})
