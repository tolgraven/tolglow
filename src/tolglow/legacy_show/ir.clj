(ns tolglow.legacy-show.ir
  "Expression helpers shared by the imported legacy show (#1483).

  The legacy show ran Afterglow oscillators whose period was a cue variable
  ratio, `beats / cycles`. Those become phase accumulators here, so turning a
  rate knob changes speed from the phase already reached instead of jumping.
  Random draws in the legacy effects become hashes of a step count and a
  `:seed` parameter, so the same seed replays the same frames."
  (:require [tolglow.effects :as fx]))

(def tau (* 2.0 Math/PI))

(def p fx/param)

(defn op [operator & args] {:op operator :args (mapv fx/expression args)})

(defn fract [value] (op :fract value))

(defn floor [value] (op :floor value))

(defn absolute [value] (op :abs value))

(defn sin [value] (op :sin value))

(defn cos [value] (op :cos value))

(defn minimum [a b] (op :min a b))

(defn maximum [a b] (op :max a b))

(defn radians [degrees] (fx/multiply degrees (/ Math/PI 180.0)))

(def x (fx/position :x))

(def y (fx/position :y))

(def z (fx/position :z))

(def beat
  "Transport beat, so patterns stay locked to the bar whenever a cue starts."
  {:op :beat :clock :absolute})

(defn accumulator
  "Cycles of a cue-local phase advancing `1 / period` per beat (or bar with
  `{:unit :bars}`). `period` may read parameters. Oscillators start on the
  transport phase, as the legacy ones did; pass `{:from :launch}` for step
  chases, which the legacy step params began at step 1 on launch."
  ([id period] (accumulator id period {}))
  ([id period {:keys [unit from] :or {unit :beats from :transport}}]
   (fx/phase-accumulator id period {:unit unit :phase-reference from})))

(defn ratio
  "The legacy `param/ratio`: `beats / cycles`, guarded against zero cycles."
  ([] (ratio :beats :cycles))
  ([beats cycles] (fx/divide (p beats) (maximum (p cycles) 1.0e-3))))

(defn unit-sine
  "Afterglow's sine oscillator over `cycles`: 0 at zero, 1 at half a cycle."
  [cycles]
  (fx/subtract 0.5 (fx/multiply 0.5 (cos (fx/multiply tau cycles)))))

(defn unit-triangle
  "Afterglow's triangle: 0 at zero, 1 at half a cycle."
  [cycles]
  (fx/subtract 1.0 (absolute (fx/subtract (fx/multiply 2.0 (fract cycles)) 1.0))))

(defn unit-saw
  "Afterglow's sawtooth: rises from 0 to 1 each cycle."
  [cycles]
  (fract cycles))

(defn unit-square
  "1 for the first `width` of each cycle."
  [cycles width]
  (fx/subtract 1.0 (floor (fx/add (fract cycles) (fx/subtract 1.0 (fx/clamp width))))))

(defn noise
  "A repeatable value in [0,1) from the sum of `terms`."
  [& terms]
  (fract (fx/multiply 43758.5453 (sin (apply fx/add terms)))))

(defn step-fade
  "A step index that crosses to the next step over `fade` of a step centred
  on the boundary, as Afterglow's step params did with `:fade-fraction`.
  Step 0 starts half a fade after launch."
  [cycles fade]
  (let [shifted (fx/add cycles (fx/multiply 0.5 fade))]
    (fx/add (floor shifted) -1.0
            (fx/clamp (fx/divide (fract shifted) (fx/add fade 1.0e-6))))))

(defn wrap
  "`value` modulo `n` for a positive constant `n`."
  [value n]
  (fx/multiply n (fract (fx/divide value n))))

(defn stage-blend
  "Crossfade per-stage values across a looping chase of `steps` stages.
  `f` takes a stage index expression and returns that stage's value; the
  result fades from one stage's value to the next over `fade` centred on
  each boundary."
  [cycles steps fade f]
  (let [index (step-fade cycles fade)
        stage (wrap (floor index) (double steps))
        next-stage (wrap (fx/add stage 1.0) (double steps))]
    (fx/mix (f stage) (f next-stage) (fract index))))

(defn select
  "1 when `index` lies within half a unit of `target`, falling linearly to 0
  one unit away. With a step-fade index this crossfades neighbouring steps."
  [index target]
  (fx/clamp (fx/subtract 1.0 (absolute (fx/subtract index target)))))

(defn lerp [low high amount] (fx/mix low high amount))

(defn pan-tilt-direction
  "Afterglow's direction from pan and tilt in degrees (`vector-from-pan-tilt`):
  pan 0, tilt 0 faces the audience (+Z), positive pan turns toward +X and
  positive tilt lowers the beam."
  [pan tilt]
  (let [pan (radians pan) tilt (radians tilt)]
    (fx/xyz (fx/multiply (sin pan) (cos tilt)) (fx/multiply -1.0 (sin tilt))
            (fx/multiply (cos pan) (cos tilt)))))

(defn calibrated
  "Normalized channel value for `degrees` from home on an axis calibrated as
  Afterglow's `[centre half-circle]` DMX pair."
  [[centre half-circle] degrees]
  (fx/clamp (fx/divide (fx/add centre (fx/multiply degrees (/ half-circle 180.0))) 255.0)))

(defn at-least
  "1 when `value` >= `edge`, otherwise 0."
  [value edge]
  (floor (fx/clamp (fx/add 1.0 (fx/subtract value edge)) 0.0 1.0)))

(defn legacy-clamp
  "`tolglow.util/clamp`: `high` when `value` >= `high`, else at least `low`.
  It never faults when `low` > `high`, as an IR clamp does; then any value
  below `high` gives `low`."
  [value low high]
  (fx/mix (maximum value low) high (at-least value high)))

(defn smooth
  "Smoothstep of a value clamped to [0,1]."
  [t]
  (let [t (fx/clamp t)]
    (fx/multiply t t (fx/subtract 3.0 (fx/multiply 2.0 t)))))

(defn random-steps
  "The legacy `param/rng` as a repeatable signal: a hashed value in [0,1) for
  each whole cycle, crossing to the next over `fade` centred on the boundary."
  [cycles fade seed]
  (let [index (step-fade cycles fade)
        step (floor index)
        value (fn [k] (noise (fx/multiply 12.9898 k) (fx/multiply 78.233 seed)))]
    (fx/mix (value step) (value (fx/add step 1.0)) (fract index))))
