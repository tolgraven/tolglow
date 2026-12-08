(ns tolglow.legacy-show.dimmer
  "The legacy main dimmer page (`tolglow.page/main-dimmer`) as native effects
  on the 2023 gig rig (#1483), in the cell format of
  `tolglow.legacy-show.movement`.

  The page was built twice: page [0 0] with a column per legacy group (all
  fixtures first) and page [1 0] with a column per main fixture unit. Row 0
  holds a held colour strobe per column (`tolglow.cue/strobe`) and rows 1-7
  a dimmer oscillator per `tolglow.param/types` entry (`tolglow.cue/auto`
  through `param-page`). Column 7 is the all-fixture `param-column`.

  Dimmer levels are unit levels (legacy DMX / 255) and combine highest-takes-
  precedence with the cues beneath, as Afterglow's `dimmer-effect` did."
  (:require [clojure.string :as str]
            [tolglow.effects :as fx]
            [tolglow.legacy-show.colors :as colors]
            [tolglow.legacy-show.ir :as ir :refer [p]]
            [tolglow.legacy-show.rig :as rig]))

(defn- look [id options & layers]
  (apply fx/effect id (merge {:duration {:bars 4}} options) layers))

(defn- cell
  ([at effect cue legacy] (cell at effect cue legacy {}))
  ([at effect {:keys [color] :as cue} legacy extra]
   (merge {:at at :effect effect :legacy legacy
           :cue (-> cue (dissoc :color) (assoc :swatch (colors/hex color)))}
          extra)))

(defn- skip [at legacy reason] {:at at :legacy legacy :skip reason})

(def legacy-groups
  "`(cfg :fixtures :groups)` in the legacy config: the columns of page [0 0]
  after the all-fixture column."
  [:moving :moving-mini :wash :cob :strip :tube])

(def main-fixture-units
  "`tolglow.config/main-fixture-units`: the columns of page [1 0]."
  [:moving-1 :moving-2 :moving-3 :moving-4
   :moving-mini-1 :moving-mini-2 :moving-mini-3 :moving-mini-4])

(def param-types
  "`tolglow.param/types` in row order, with each type's pad colour."
  [["held" :antiquewhite2] ["level" :white] ["random" :lightskyblue3]
   ["sawtooth" :salmon3] ["triangle" :orangered1] ["sine" :navajowhite2]
   ["square" :darkseagreen4]])

(defn- group-key [group] (if group (name group) "all"))

(defn- group-label
  "The legacy `group-parts` name prefix: the capitalised group, or All."
  [group]
  (if group (str/capitalize (name group)) "All"))

(defn effect-key
  "The legacy Afterglow effect key of `group`'s cues built with `suffix`:
  `tolglow.cue/group-parts` keyed a cue `<group>-<suffix>`, or `suffix` alone
  for all fixtures. Launching a cue ended the running cue with the same key."
  [group suffix]
  (keyword (if group (str (name group) "-" suffix) suffix)))

(def dimmer-suffix
  "`cue/auto` keyed its cues by `(str fx-fn)`, the printed dimmer-effect
  function (`afterglow.effects.dimmer$dimmer_effect@<hash>`), so every
  oscillator row of a column shared one key. The import names it without the
  object hash."
  "dimmer-effect")

(def ^:private velocity-axes
  "A legacy velocity variable: pad velocity sets it at launch (Strike, or the
  `:velocity` flag where no expressive mapping is set) and pad pressure moves
  it while held, as Afterglow's aftertouch did."
  {:velocity true :control/axis [:strike :pressure]})

;; ---------------------------------------------------------------- strobes

(defn- strobe-function
  "The attribute and DMX span of fixture `id`'s strobe function."
  [id]
  (first (for [attribute [:strobe :shutter]
               f (get-in rig/fixtures [id :channels attribute :functions])
               :when (= :strobe (:type f))]
           [attribute f])))

(defn strobe
  "`tolglow.cue/strobe` running `tolglow.fx/color-strobe`: full dimmers, a
  grey of `:lightness`, and each fixture's strobe channel at `:level` percent
  of its strobe span, as Afterglow's `function-effect` scaled it. Velocity
  sets `:level`. The legacy colour parameter set the base colour under the
  wrong key (`:color` for `:base-color`), so `:lightness` lit a neutral grey
  and the shared `:strobe-color` only tinted the pads; the import keeps the
  grey."
  [group suffix]
  (let [ids (rig/resolve-name group)]
    (apply look (keyword (str "dimmer-strobe-" (group-key group) suffix))
           {:name (str (group-label group) " Strobe") :targets ids
            :params {:level (fx/parameter 100.0 (merge {:bounds [0.0 100.0]} velocity-axes))
                     :lightness [0.9 0.0 1.0]}}
           (fx/intensity 1.0 {:blend :max})
           (fx/color (fx/multiply [1.0 1.0 1.0] (p :lightness)))
           (for [id ids
                 :let [[attribute {:keys [start end]}] (strobe-function id)]
                 :when attribute]
             (fx/output attribute
                        (fx/clamp (fx/divide (fx/add (double start)
                                                     (fx/multiply (double (- end start))
                                                                  (fx/divide (p :level) 100.0)))
                                             255.0))
                        {:targets [id]})))))

;; ------------------------------------------------------- dimmer oscillators

(def ^:private common
  "`[:beats :cycles :min-dmx :max-dmx :phase]`, DMX bounds as unit levels."
  {:beats [4.0 1.0 32.0] :cycles [1.0 1.0 8.0] :min [0.0 0.0 1.0] :max [1.0 0.0 1.0]
   :phase [0.0 0.0 1.0]})

(def ^:private scale {:gain [1.0 0.0 5.0] :offset [0.0 -1.0 1.0]})

(def type-params
  "The cue variables of each `tolglow.config/param-data` entry plus the
  `:alpha` every `cue/auto` added."
  {"held" {:level (fx/parameter 1.0 (merge {:bounds [0.0 1.0]} velocity-axes))}
   "level" {:level [(/ 200.0 255.0) 0.0 1.0]}
   "random" (merge common {:min-change [0.15 0.0 0.33] :fade-fraction [0.25 0.0 1.0]
                           :seed [0.0 0.0 9999.0]})
   "sawtooth" (merge common {:down [1.0 0.0 1.0]} scale)
   "triangle" (merge common scale)
   "sine" (merge common scale)
   "square" (merge common {:width [4.0 1.0 16.0]})})

(defn- random-wave
  "`tolglow.param/rng`: a new hashed value each step of `beats / cycles`
  beats from launch, eased into over `:fade-fraction` centred on the step
  boundary with Afterglow's default sine fade curve."
  []
  (let [index (ir/step-fade (fx/add (ir/accumulator :step (ir/ratio) {:from :launch}) (p :phase))
                            (p :fade-fraction))
        step (ir/floor index)
        eased (fx/subtract 0.5 (fx/multiply 0.5 (ir/cos (fx/multiply Math/PI (ir/fract index)))))
        value (fn [k] (ir/noise (fx/multiply 12.9898 k) (fx/multiply 78.233 (p :seed))))]
    (fx/mix (value step) (value (fx/add step 1.0)) eased)))

(defn- oscillator
  "The Afterglow oscillator of `type` on the transport phase, 0 to 1."
  [type]
  (let [cycles (fx/add (ir/accumulator :lfo (ir/ratio)) (p :phase))]
    (case type
      "sawtooth" (fx/mix (ir/unit-saw cycles) (fx/subtract 1.0 (ir/unit-saw cycles)) (p :down))
      "triangle" (ir/unit-triangle cycles)
      "sine" (ir/unit-sine cycles)
      "square" (ir/unit-square cycles (fx/divide 1.0 (ir/maximum (p :width) 1.0))))))

(def ^:private scale-types #{"sawtooth" "triangle" "sine"})

(defn level
  "The dimmer level of a param type, as `param/auto-vm-dev` computed it:
  the oscillator spans `:min`..`:max`, then `offset * max + gain * value`,
  clamped to `:min`..`:max` the legacy way (`ir/legacy-clamp`), so `:min`
  above `:max` never faults."
  [type]
  (case type
    ("held" "level") (p :level)
    "random" (ir/legacy-clamp (ir/lerp (p :min) (p :max) (random-wave)) (p :min) (p :max))
    (let [value (ir/lerp (p :min) (p :max) (oscillator type))
          value (if (contains? scale-types type)
                  (fx/add (fx/multiply (p :offset) (p :max)) (fx/multiply (p :gain) value))
                  value)]
      (ir/legacy-clamp value (p :min) (p :max)))))

(defn dimmer
  "`tolglow.cue/auto` with `dimmer-effect`: the param type's level on the
  group's dimmers, times `:alpha`."
  [type group suffix]
  (look (keyword (str "dimmer-" type "-" (group-key group) suffix))
        {:name (str (group-label group) " " (str/capitalize type))
         :targets (rig/resolve-name group)
         :params (assoc (type-params type) :alpha [1.0 0.0 1.0])}
        (fx/intensity (fx/multiply (p :alpha) (level type)) {:blend :max})))

;; ------------------------------------------------------------------ pages

(defn- unpatched [group]
  (str (name group) " was not patched at the 2023 gig."))

(defn- column
  "Cells for one column: the strobe on row 0 (unless `strobe?` is false) and
  a dimmer per param type above it."
  [x group suffix {:keys [strobe? cue-suffix source] :or {strobe? true}}]
  (let [patched? (seq (rig/resolve-name group))
        group-arg (if group (str group) "nil")]
    (concat
     (when strobe?
       (let [legacy (str "tolglow.cue/strobe " group-arg ", :velocity-target :level")]
         [(if patched?
            (cell [x 0] (strobe group suffix)
                  {:name (str (group-label group) " Strobe") :color :mediumpurple2 :tags [:strobe]
                   :priority 11000 :launch-mode :held :effect-key (effect-key group "strobe")}
                  legacy)
            (skip [x 0] legacy (unpatched group)))]))
     (for [[i [type color]] (map-indexed vector param-types)
           :let [at [x (inc i)]
                 legacy (str source " " group-arg " \"" type "\" dimmer-effect")]]
       (if patched?
         (cell at (dimmer type group suffix)
               (cond-> {:name (str (group-label group) " " (str/capitalize type)) :color color
                        :tags [:intensity] :priority 10 :effect-key (effect-key group dimmer-suffix)}
                 (= "held" type) (assoc :launch-mode :held))
               legacy
               (if cue-suffix {:cue-suffix cue-suffix} {}))
         (skip at legacy (unpatched group)))))))

(defn page
  "Cells of `tolglow.page/main-dimmer` for `groups` (nil is all fixtures),
  effect IDs ending in `suffix`. With `globals?`, column 7 holds the
  all-fixture param column."
  [groups globals? suffix]
  (let [columns (into {} (map-indexed (fn [x group] [x (column x group suffix {:source "tolglow.cue/param-page"})]))
                      groups)
        columns (assoc columns 7
                       (concat
                        [(skip [7 0] "tolglow.page/main-dimmer :strobe-color cue (blank effect, colour variable)"
                               (str "A blank cue whose colour variable edited the shared :strobe-color show "
                                    "variable, which only tinted the strobe pads (the legacy strobe never lit "
                                    "it). Cue :variables set fixed values, not a knob, and nothing reads "
                                    ":strobe-color, so the pad stays out."))]
                        (if globals?
                          (column 7 nil suffix {:strobe? false :source "tolglow.cue/param-column"
                                                :cue-suffix (when (some nil? groups) "-2")})
                          (rest (get columns 7)))))]
    (vec (mapcat columns (sort (keys columns))))))

(def main-page
  "Page [0 0]: all fixtures and each legacy group, globals on."
  (page (into [nil] legacy-groups) true ""))

(def units-page
  "Page [1 0]: a column per main fixture unit. The page config passed
  `:globals false`, but `main-dimmer` read `:globals?`, so the all-fixture
  param column still took column 7 (`:moving-mini-4`) here, and the
  strobe-colour pad its strobe."
  (page main-fixture-units true "-units"))
