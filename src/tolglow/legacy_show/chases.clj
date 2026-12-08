(ns tolglow.legacy-show.chases
  "The legacy effects-2 page (`tolglow.page/effects-2`, page [1 2]) as native
  effects on the 2023 gig rig (#1483): colour chases, one-shot \"shoot\" cues
  and the strobe chase tests.

  Each legacy `afterglow.effects/chase` becomes one stateless effect. Its
  position is an expression of a launch-referenced phase accumulator, the
  chase elements are steps, and every output weighs each step by how close
  the position is to it, so neighbouring steps crossfade as the legacy fade
  did. Cells use `tolglow.legacy-show.movement`'s format.

  The rendering follows the legacy assigners where the native layers can:
  dimmer writes are highest-takes-precedence (`:max`), as Afterglow's
  `dimmer-effect` was, and colour writes replace. A legacy blank step, or a
  step for a group the gig never patched, left fixtures to the cues beneath,
  and so does each colour output here: its per-head opacity is the weight of
  the steps that colour the fixture. blanker-blacker only ever darkens, so it
  multiplies the colour beneath instead and does pass its blank steps through."
  (:require [tolglow.effects :as fx]
            [tolglow.legacy-show.colors :as colors]
            [tolglow.legacy-show.ir :as ir :refer [p]]
            [tolglow.legacy-show.rig :as rig]))

(defn- look [id options & layers]
  (apply fx/effect id (merge {:duration {:bars 4}} options) layers))

(defn- cell
  [at effect {:keys [color] :as cue} legacy]
  {:at at :effect effect :legacy legacy
   :cue (-> cue (dissoc :color) (assoc :swatch (colors/hex color)))})

;; ------------------------------------------------------------ step position

(defn- sine-curve
  "Afterglow's `:sine` fade curve: eases a 0..1 fade in and out."
  [t]
  (fx/subtract 0.5 (fx/multiply 0.5 (ir/cos (fx/multiply Math/PI t)))))

(defn step-position
  "Afterglow's `build-step-param` as a 0-based chase index from `steps`, the
  steps elapsed since launch. The fade lasts `fade` of a step and is centred
  on the step boundary, so at launch, with a fade, the index is -0.5: half
  the last element and half the first, as the legacy step started at 0.5."
  [steps fade curve]
  (let [f (ir/maximum fade 1.0e-9)
        s (fx/add steps (fx/multiply 0.5 f) 1.0e-7)
        t (fx/clamp (fx/divide (ir/fract s) f))]
    (fx/add (ir/floor s) -1.0 (if (= :sine curve) (sine-curve t) t))))

(defn- launch-steps
  "Steps since launch, one every `period` beats."
  [id period]
  (fx/phase-accumulator id period {:phase-reference :launch}))

(defn- ratio [beats cycles] (fx/divide (p beats) (ir/maximum (p cycles) 1.0e-3)))

(defn looped
  "Weight function for a `:loop` chase of `n` elements at index `v`."
  [v n]
  ;; Neighbouring weights always sum to 1, so coverage may use the blank complement.
  (with-meta
   (fn [k]
    (let [w (ir/wrap (fx/subtract v (double k)) n)]
      (ir/maximum (ir/select w 0.0) (ir/select w (double n)))))
   {::unit-sum true}))

(defn unlooped
  "Weight function for a chase without `:beyond`: outside its elements it is
  blank."
  [v]
  (fn [k] (ir/select v (double k))))

(defn bounced
  "Afterglow's `:bounce`: the elements, then back through the middle ones."
  [elements]
  (vec (concat elements (butlast (reverse (butlast elements))))))

;; ------------------------------------------------------------------- parts

(def ^:private white [1.0 1.0 1.0])

(def ^:private black [0.0 0.0 0.0])

(def ^:private all-fixtures (rig/resolve-name nil))

(def ^:private shuttered
  "Heads whose shutter rests closed: the 60 W beam."
  (filterv #(get-in rig/fixtures [% :channels :shutter]) all-fixtures))

(defn- set-color
  "`(tolfx/color c :fixtures name)`; `name` nil is every fixture."
  ([c] (set-color c nil))
  ([c group] {:targets (rig/resolve-name group) :color (if (vector? c) c (colors/rgb c))}))

(def ^:private blackout (set-color :black))

(def ^:private strobe-params
  {:strobe-rate [8.0 0.5 16.0] :strobe-duty [0.35 0.05 1.0]})

(defn- strobe
  "The page's `strobe`: `tolfx/color-strobe` at `level` (0-100) and
  `lightness` (percent) on a group. The legacy strobe drove each fixture's
  free-running strobe channel; this one gates the colour on the transport
  beat, `level`/100 of `:strobe-rate` flashes per beat, so it stays in time.
  The flash is white: `color-strobe` passed its colour under a key
  `param/color` never read, and the page's percent lightness clamped to 1.
  The dimmer goes to full."
  [group level _lightness]
  (let [gate (ir/at-least (p :strobe-duty)
                          (ir/fract (fx/multiply ir/beat (p :strobe-rate) (/ level 100.0))))]
    {:targets (rig/resolve-name group)
     :color (fx/multiply white gate)
     :dimmer 1.0}))

(defn- bloom-level
  "`tolfx/bloom`: 1 within `width`/2 of `fraction` of the way out from the
  reference point (X/Y distance, Z ignored), fading over `halo` times `width`
  beyond that."
  [targets [rx ry] fraction width halo]
  (let [distance (fn [[x y]] (Math/sqrt (+ (Math/pow (- x rx) 2) (Math/pow (- y ry) 2))))
        furthest (apply max (map (comp distance rig/position) targets))
        d (fx/divide (ir/op :sqrt (fx/add (fx/multiply (fx/subtract ir/x rx) (fx/subtract ir/x rx))
                                          (fx/multiply (fx/subtract ir/y ry) (fx/subtract ir/y ry))))
                     furthest)]
    (fx/clamp (fx/subtract 1.0 (fx/divide (fx/subtract (ir/absolute (fx/subtract d fraction))
                                                       (fx/multiply 0.5 width))
                                          (ir/maximum (fx/multiply halo width) 1.0e-6))))))

(defn- bloom
  "A bloom of `color` over every fixture from the legacy rig centre
  (`(cfg :measure :default)`, X 0 at rig height)."
  [color fraction]
  {:targets all-fixtures
   :color (fx/multiply (colors/rgb color) (bloom-level all-fixtures [0.0 (:rig rig/venue)] fraction 0.5 0.5))})

(def ^:private head-hash
  (ir/noise (fx/multiply 12.9898 ir/x) (fx/multiply 78.233 ir/y) (fx/multiply 37.719 ir/z)))

(defn- sparkle-level
  "`sparkle`: each frame of the legacy show (25 ms) gave each head `chance`
  of a spark that faded over `fade-ms`. Here each head, at its own offset,
  draws once per `fade-ms` whether a spark starts, with the chance of at
  least one legacy spark in that time, from a hash of the head, the slot and
  `:seed`."
  [chance fade-ms]
  (let [time (fx/add (fx/divide {:op :time} (ir/maximum fade-ms 1.0)) head-hash)
        slot (ir/floor time)
        odds (fx/subtract 1.0 (ir/op :pow (fx/subtract 1.0 (fx/clamp chance)) (fx/divide fade-ms 25.0)))
        drawn (ir/noise (fx/multiply 4.1414 slot) (fx/multiply 1.618 (p :seed)) (fx/multiply 7.31 head-hash))]
    (fx/multiply (ir/at-least odds drawn) (fx/subtract 1.0 (ir/fract time)))))

(defn- sparkle [chance fade-ms]
  {:targets all-fixtures :color (fx/multiply white (sparkle-level chance fade-ms))})

;; ------------------------------------------------------------------ chases

(defn- weighted-sum [weight terms]
  (apply fx/add (for [[k value] terms] (fx/multiply (weight k) value))))

(defn chase-outputs
  "Outputs playing `elements` (each a vector of parts: `:targets` with a
  `:color` and/or `:dimmer` expression) weighted by `weight`, a function of
  the element index. Fixtures with the same steps share one output."
  [elements weight]
  (let [terms (reduce (fn [acc [k parts]]
                        (reduce (fn [acc part]
                                  (reduce (fn [acc [attribute id]]
                                            (update acc [attribute id] (fnil conj []) [k (attribute part)]))
                                          acc (for [attribute [:color :dimmer] :when (attribute part)
                                                    id (:targets part)]
                                                [attribute id])))
                                acc parts))
                      {} (map-indexed vector elements))
        groups (group-by (fn [[[attribute _] ts]] [attribute ts]) terms)
        lit (set (map (comp second key) terms))]
    (concat
     (for [[[attribute ts] entries] (sort-by (comp str first) groups)
           :let [targets (vec (sort (map (comp second first) entries)))]]
       (case attribute
         ;; A blank step leaves a fixture to the cues beneath (#1520): the
         ;; steps that colour it set how much the chase covers what is beneath.
         :color (let [coloured (set (map first ts))
                      blanks (remove coloured (range (count elements)))]
                  (if (empty? blanks)
                    (fx/color (weighted-sum weight ts) {:targets targets})
                    ;; Sum whichever side has fewer steps (big chases near the node
                    ;; limit); the blank complement needs weights that sum to 1.
                    (let [coverage (fx/clamp (if (and (::unit-sum (meta weight)) (< (count blanks) (count coloured)))
                                               (fx/subtract 1.0 (apply fx/add (map weight blanks)))
                                               (apply fx/add (map weight coloured))))]
                      (fx/color (weighted-sum weight ts)
                                {:targets targets :opacity coverage :premultiplied? true}))))
         :dimmer (fx/intensity (weighted-sum weight ts) {:targets targets :blend :max})))
     (when-let [beams (seq (filter lit shuttered))]
       [(fx/output :shutter (/ 12.0 255.0) {:targets (vec beams)})]))))

(defn- chase-targets [elements]
  (vec (sort (distinct (mapcat :targets (apply concat elements))))))

(defn chase
  "One effect for a legacy chase."
  [id options elements weight]
  (apply look id (merge {:targets (chase-targets elements)} options) (chase-outputs elements weight)))

(def ^:private beats-cycles {:beats [4.0 1.0 32.0] :cycles [1.0 1.0 8.0]})

(def color-chase-colors [:royalblue :orangered :purple :white])

(defn color-chase
  "`tolglow.cue/auto-chase` over global colours. `pad` interleaves each
  colour with that many steps: blanks, then black when `black?`."
  [id name pad]
  (let [elements (vec (mapcat (fn [c] (into [[(set-color c)]] pad)) color-chase-colors))
        v (step-position (launch-steps :step (ratio :beats :cycles)) (p :fade-fraction) :sine)]
    (chase id {:name name :params (merge beats-cycles {:fade-fraction [0.25 0.0 1.0]})}
           elements (looped v (count elements)))))

(def chase-test-1
  "\"Chase Test 1\": strobes and colours on one group at a time."
  (let [elements [[(strobe :moving-mini 87 60)] [(set-color :black)]
                  [(strobe :wash 97 80)] [(set-color :royalblue :moving-mini)]
                  [(strobe :strip 99 100)] [(set-color :lightgoldenrodyellow :wash)]
                  [(strobe :moving 70 100)] []]
        v (step-position (launch-steps :step (ratio :beats :cycles)) (p :fade) :sine)]
    (chase :chase-test-1
           {:name "Chase Test 1"
            :params (merge strobe-params {:beats [16.0 1.0 32.0] :cycles [3.0 1.0 16.0] :fade [0.3 0.0 1.0]})}
           elements (looped v (count elements)))))

(def chase-test-2
  "\"Chase Test 2\": strobe a group, black out, next group, bouncing, a step
  per beat."
  (let [elements (bounced [[(strobe :moving 77 70)] [blackout]
                           [(strobe :moving-mini 82 50)] [blackout]
                           [(strobe :wash 97 70)] [blackout]
                           [(strobe :moving 60 99)] [(set-color :black :moving)]])
        v (step-position (launch-steps :step 1.0) 0.2 :sine)]
    (chase :chase-test-2 {:name "Chase Test 2" :params strobe-params}
           elements (looped v (count elements)))))

(def chase-test-3
  "\"Chase Test 3\": the position is a random value between `:min` and
  `:max`, a new one each step, so the chase jumps around its first elements
  and crossfades two neighbours at a time."
  (let [elements [[(strobe :moving 80 50)] [blackout] [] [blackout]
                  [(strobe :wash 97 100)] [(set-color :royalblue :moving-mini)]
                  [(strobe :moving-beam 47 100)] [blackout]
                  [(set-color :orangered :moving-mini)] [blackout]
                  [(set-color :seagreen :wash)] [blackout]
                  [(strobe :moving-mini 70 100)] [blackout]
                  [(strobe :moving 90 100)] [blackout]]
        draw (step-position (launch-steps :draw (ratio :beats :cycles)) (p :fade-fraction) :sine)
        value (fn [k] (ir/lerp (p :min) (p :max) (ir/noise (fx/multiply 12.9898 k) (fx/multiply 78.233 (p :seed)))))
        position (fx/mix (value (ir/floor draw)) (value (fx/add (ir/floor draw) 1.0)) (ir/fract draw))]
    (chase :chase-test-3
           {:name "Chase Test 3"
            :params (merge strobe-params
                           {:beats [1.0 1.0 32.0] :cycles [1.0 1.0 16.0] :fade-fraction [0.25 0.0 1.0]
                            :min [0.0 0.0 16.0] :max [8.0 0.0 16.0] :seed [0.0 0.0 9999.0]})}
           elements (looped (fx/subtract position 1.0) (count elements)))))

(def ^:private osc-params
  (merge beats-cycles {:phase [0.0 0.0 1.0] :min [1.0 0.0 8.0] :max [8.0 0.0 8.0] :seed [0.0 0.0 9999.0]}))

(defn- sine-chase
  "\"Chase osc\" and \"Chase rand\": a sine between `:min` and `:max` moves
  through the elements and back; outside them is blank."
  [id name bloom-fraction]
  (let [elements [[] [(set-color :lightgreen)] [(strobe :tube 60 100)] [blackout]
                  [(bloom :orange bloom-fraction)] [] [] [(sparkle 0.001 500.0)]]
        position (ir/lerp (p :min) (p :max)
                          (ir/unit-sine (fx/add (ir/accumulator :osc (ratio :beats :cycles)) (p :phase))))]
    (chase id {:name name :params osc-params} elements (unlooped (fx/subtract position 1.0)))))

(def ^:private seed-draw (ir/noise (fx/multiply 78.233 (p :seed)) 0.5))

(def chase-osc
  "The bloom's legacy fraction was drawn once per launch from 0.15-0.85."
  (sine-chase :chase-osc "Chase osc" (fx/add 0.15 (fx/multiply 0.7 seed-draw))))

(def chase-random
  "The bloom's legacy fraction was drawn once per launch from 0-1."
  (sine-chase :chase-random "Chase rand" seed-draw))

(def blanker-blacker
  "\"blanker-blacker\": every other step blacks out what is beneath. Its
  colour output is a grey mask the layer multiplies the colour beneath by,
  so blank steps pass it through. The legacy second step, a global dimmer at
  0, was highest-takes-precedence and so changed nothing; it is blank here."
  (let [blacks #{3 5 7}
        v (step-position (launch-steps :step (ratio :beats :cycles)) (p :fade) :sine)
        weight (looped v 8)
        mask (fx/subtract 1.0 (apply fx/add (map weight blacks)))]
    (look :chase-blanker-blacker
          {:name "blanker-blacker" :targets all-fixtures
           :params (merge beats-cycles {:fade [0.5 0.0 1.0]})
           :layer {:transforms [{:attribute :color
                                 :value {:op :multiply
                                         :args [{:op :previous :attribute :color :default black}
                                                {:op :incoming :attribute :color}]}}]}}
          (fx/color (fx/multiply white mask)))))

;; --------------------------------------------------------------- one-shots

(def ^:private shoot-envelope
  "`tolglow.cue/one-shot` crossfaded from the lighting beneath into its
  effect over about a beat and ended it after four: `:fade :mix` (#1521)."
  {:attack {:beats 1} :release {:beats 1/4} :attributes [:color] :fade :mix})

(defn- shoot [id name options & layers]
  (apply fx/effect id (merge {:name name :targets all-fixtures :duration {:beats 4} :envelope shoot-envelope}
                             options)
         layers))

(def shoots
  "The six `cue/one-shot :shoot` effects, in pad order."
  [(shoot :chase-shoot-orange "Shoot orange" {} (fx/color (colors/rgb :orange)))
   (shoot :chase-shoot-blue-htp "Shoot blue (HTP)" {} (fx/color (colors/rgb :blue) {:blend :max}))
   (shoot :chase-shoot-blue "Shoot blue" {} (fx/color (colors/rgb :blue)))
   (shoot :chase-shoot-black "Shoot black" {} (fx/color black))
   (shoot :chase-shoot-sparkle "Shoot sparkle"
          {:params {:chance [0.3 0.0 1.0] :fade-time [200.0 1.0 2500.0] :seed [0.0 0.0 9999.0]}}
          ;; tolglow.fx/sparkle tested a tenth of :chance each frame.
          (fx/color (fx/multiply white (sparkle-level (fx/multiply 0.1 (p :chance)) (p :fade-time)))))
   (shoot :chase-shoot-bloom "Shoot bloom"
          {:params {:width [0.2 0.0 1.0] :halo [0.5 0.0 1.0]}}
          (fx/color (fx/multiply white (bloom-level all-fixtures [0.0 0.0]
                                                    (ir/unit-sine (fx/divide ir/beat 4.0))
                                                    (p :width) (p :halo)))))])

;; -------------------------------------------------------------------- page

(def effects-2-page
  "Cells of `tolglow.page/effects-2` (page [1 2] of the legacy grid)."
  (let [prio (fn [n m] (assoc m :priority n))
        shoot-legacy ["tolfx/color :orange" "tolfx/color :blue :htp? true" "tolfx/color :blue"
                      "tolfx/color :black :htp? false" "tolfx/sparkle all :chance 0.3 :fade-time 200"
                      "tolfx/bloom all :width 0.2 :fraction (param/quick-lfo \"sine\")"]]
    (into
     [(cell [0 0] chase-random (prio 10000 {:name "Chase rand" :color :yellow :tags [:color] :effect-key :chase-random})
            "tolglow.page/effects-2 :chase-random \"Chase rand\"")
      (cell [4 1] chase-test-1 (prio 1000 {:name "Chase Test 1" :color :magenta :tags [:color :strobe] :effect-key :chase})
            "tolglow.page/effects-2 :chase \"Chase Test 1\"")
      (cell [4 2] chase-test-2 (prio 10000 {:name "Chase Test 2" :color :magenta :tags [:color :strobe] :effect-key :chase})
            "tolglow.page/effects-2 :chase \"Chase Test 2\"")
      (cell [4 3] chase-test-3 (prio 20000 {:name "Chase Test 3" :color :magenta :tags [:color :strobe] :effect-key :chase})
            "tolglow.page/effects-2 :chase \"Chase Test 3\"")
      (cell [4 4] chase-osc (prio 10000 {:name "Chase osc" :color :yellow :tags [:color] :effect-key :chase-osc})
            "tolglow.page/effects-2 :chase-osc \"Chase osc\"")
      (cell [4 6] blanker-blacker (prio 30000 {:name "blanker-blacker" :color :orange :tags [:color] :effect-key :chase-fade})
            "tolglow.page/effects-2 :chase-fade \"blanker-blacker\"")
      (cell [5 1] (color-chase :chase-color "Color chase" [])
            (prio 0 {:name "Color chase" :color :white :tags [:color] :effect-key :color-chase})
            "tolglow.cue/auto-chase :color-chase")
      (cell [5 2] (color-chase :chase-color-pad "Color chase pad" [[] [] [blackout]])
            (prio 0 {:name "Color chase pad" :color :white :tags [:color] :effect-key :color-chase})
            "tolglow.cue/auto-chase :color-chase :pad? true")
      (cell [5 3] (color-chase :chase-color-gap "Color chase gap" [[]])
            (prio 0 {:name "Color chase gap" :color :white :tags [:color] :effect-key :color-chase})
            "tolglow.cue/auto-chase :color-chase :pad? true :pad [(fx/blank)]")]
     (for [[i effect legacy] (map vector (range) shoots shoot-legacy)]
       (cell [6 i] effect
             {:name (:name effect) :color :white :tags [:color] :priority 100000
              :launch-mode :one-shot :effect-key :shoot}
             (str "tolglow.cue/one-shot :shoot " legacy))))))
