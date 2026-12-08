(ns tolglow.legacy-show.effects
  "The legacy effects page (`tolglow.page/effects`, page [0 2]) as native
  effects on the 2023 gig rig (#1483): sparkles, blooms, confetti, pan/tilt
  stripes and pinstripes, plus the code pads, which become skips naming the
  Tolglow command that replaces each.

  Cells use the format of `tolglow.legacy-show.movement`. Three columns were
  placed by `tolglow.cue/put`, which fills a column upwards from the row the
  previous `put` reached: the reset pad at [2 0], reload and clear at [3 1] to
  [3 3], and confetti at [5 4] to [5 7]. The third confetti covered the
  `:bloom-link` cue set on [5 6] earlier, so that cue never had a pad.

  The import follows what each pad did. Variables a builder never read are
  left out; `docs/legacy-show.md` lists them. Random draws hash the head
  position, a step count and a `:seed` parameter, as elsewhere in the import.

  Native effects cannot mix a colour over the lighting beneath by a per-head
  amount. Coloured light (sparkles, blooms, confetti) is blended by maximum,
  which matches the legacy output wherever nothing runs beneath. Black blooms
  multiply the colour beneath, and keyhole blooms grade it, as layer
  modifiers."
  (:require [tolglow.effects :as fx]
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

(def ^:private elapsed-ms
  "Milliseconds since launch. The legacy sparkle timed its sparks in ms."
  {:op :time :clock :elapsed})

(def ^:private head-hash
  (fx/add (fx/multiply ir/x 12.9898) (fx/multiply ir/y 78.233) (fx/multiply ir/z 37.719)))

(def ^:private previous-color {:op :previous :attribute :color :default [0.0 0.0 0.0]})

(defn- filter-layer
  "A layer program replacing the colour beneath with `operator` of that colour
  and this effect's colour output."
  [operator]
  {:transforms [{:attribute :color
                 :value {:op operator :args [previous-color {:op :incoming :attribute :color}]}}]})

(defn- pure-hue
  "Fully saturated RGB for a hue in turns."
  [hue]
  (let [six (fx/multiply 6.0 (ir/fract hue))]
    (fx/rgb (fx/clamp (fx/subtract (ir/absolute (fx/subtract six 3.0)) 1.0))
            (fx/clamp (fx/subtract 2.0 (ir/absolute (fx/subtract six 2.0))))
            (fx/clamp (fx/subtract 2.0 (ir/absolute (fx/subtract six 4.0)))))))

(defn- hsl-rgb
  "RGB for HSL expressions, hue in turns."
  [hue saturation lightness]
  (fx/add lightness
          (fx/multiply (fx/subtract (pure-hue hue) 0.5)
                       (fx/subtract 1.0 (ir/absolute (fx/subtract (fx/multiply 2.0 lightness) 1.0)))
                       saturation)))

(def ^:private alpha [1.0 0.0 1.0])

(def ^:private beats-cycles {:beats [4.0 1.0 32.0] :cycles [1.0 1.0 8.0]})

;; ----------------------------------------------------------------- sparkle

(def ^:private frame-ms
  "The legacy show ran at 40 Hz; `:chance` was a probability per frame."
  25.0)

(defn sparkle
  "`tolglow.fx/sparkle` through `tolglow.cue/sparkle`: in every legacy frame
  each head sparks with probability `:chance` / 10, and a spark fades out over
  `:fade-time` ms. A head held one spark at a time, a new one replacing it.
  Here time since launch is cut into windows of `:fade-time`; each head draws
  whether it sparks in a window (with the probability of at least one legacy
  spark in that many frames) and when, from its position, the window and
  `:seed`. The newest spark shows."
  [id color]
  (let [window (p :fade-time)
        t (fx/divide elapsed-ms window)
        k (ir/floor t)
        u (ir/fract t)
        chance (fx/subtract 1.0 (ir/op :pow (fx/subtract 1.0 (fx/multiply 0.1 (p :chance)))
                                       (fx/divide window frame-ms)))
        draw (fn [n salt] (ir/noise head-hash (fx/multiply n 4.1414) (fx/multiply (p :seed) 1.618) salt))
        lit (fn [n] (ir/at-least chance (fx/add (draw n 0.0) 1.0e-9)))
        current (let [start (draw k 0.37)]
                  (fx/multiply (lit k) (ir/at-least u start) (fx/subtract 1.0 (fx/subtract u start))))
        previous (let [n (fx/subtract k 1.0)]
                   (fx/multiply (lit n) (fx/clamp (fx/subtract (draw n 0.37) u))))]
    (look id
          {:name "Sparkle" :targets rig/all-fixtures
           :params {:chance [0.0001 0.0 1.0] :fade-time [200.0 1.0 2500.0]
                    :color (fx/parameter color) :alpha alpha
                    :seed [0.0 0.0 9999.0]}}
          (fx/color (fx/multiply (p :color) (ir/maximum current previous) (p :alpha)) {:blend :max}))))

(defn- sparkle-color [base adjustments]
  (reduce colors/adjust (colors/rgb base) adjustments))

;; ------------------------------------------------------------------- bloom

(def ^:private keyhole-opacity
  "The legacy bloom's fixed `:keyhole-opacity`: outside the window 80% dims."
  0.8)

(def ^:private default-halo
  "The legacy bloom's halo when the cue gave it no `:halo` variable, in widths."
  0.5)

(defn- distance
  "The legacy bloom measure: distance from the origin in the X/Y plane over
  the furthest of the bloom's heads, so 0 at the centre and 1 at the edge."
  [targets]
  (let [furthest (apply max (for [id targets :let [[x y] (rig/position id)]]
                              (Math/sqrt (+ (* x x) (* y y)))))]
    (fx/divide (ir/op :sqrt (fx/add (fx/multiply ir/x ir/x) (fx/multiply ir/y ir/y))) furthest)))

(defn- band
  "1 within `width` around `fraction`, falling linearly to 0 over `halo`
  widths either side, as the legacy bloom placed it."
  [d fraction width halo]
  (fx/clamp (fx/subtract 1.0 (fx/divide (fx/subtract (ir/absolute (fx/subtract d fraction))
                                                      (fx/multiply 0.5 width))
                                         (fx/add (fx/multiply halo width) 1.0e-4)))))

(defn- oscillator
  "The band position for a legacy `param-type`, as `param/auto-vm` made it."
  [param-type]
  (let [cycles (ir/accumulator :bloom (ir/ratio))]
    (case param-type
      "sine" (ir/lerp (p :min) (p :max) (ir/unit-sine cycles))
      "sawtooth" (ir/lerp (p :min) (p :max) (ir/unit-saw cycles))
      "random" (ir/lerp (p :min) (p :max) (ir/random-steps cycles 0.25 (p :seed)))
      ;; `auto-vm` bound "held" to a missing level, 0, clamped to `:min`..`:max`.
      "held" (p :min))))

(defn- oscillator-params [param-type]
  (case param-type
    "held" {:min [0.0 0.0 1.0] :max [1.0 0.0 1.0]}
    (cond-> (merge beats-cycles {:min [0.0 0.0 1.0] :max [1.0 0.0 1.0]})
      (= "random" param-type) (assoc :seed [0.0 0.0 9999.0]))))

(def ^:private mod-params
  "The template `:hue-mod`, `:saturation-mod` and `:lightness-mod` variables.
  The legacy bloom never read them (the code using them was commented out),
  so they are knobs that change nothing, kept so the pads show the same
  controls. Their legacy starts (0.30, -0.10, -0.7) lay outside their own
  ranges; the hue and lightness starts are clamped to them."
  {:hue-mod [0.18 -0.18 0.18] :saturation-mod [-0.1 -0.3 0.3] :lightness-mod [-0.3 -0.3 0.3]})

(defn- bloom-light
  "A coloured band, blended by maximum over the lighting beneath."
  [id {:keys [name targets params]} color level]
  (look id {:name name :targets targets :params params}
        (fx/color (fx/multiply color level) {:blend :max})))

(defn- bloom-darken
  "A band that multiplies the colour beneath by `color`: black darkens it, as
  the legacy black blooms mixed toward black."
  [id {:keys [name targets params]} color level]
  (look id {:name name :targets targets :params params :layer (filter-layer :multiply) :post-effect? true}
        (fx/color (fx/mix [1.0 1.0 1.0] color level))))

(defn- halo-level
  "The legacy keyhole's halo weight: 0 inside the band and beyond the halo,
  rising from 0 at the halo's outer edge to 1 at the band's edge."
  [d fraction width halo]
  (let [raw (fx/subtract 1.0 (fx/divide (fx/subtract (ir/absolute (fx/subtract d fraction))
                                                     (fx/multiply 0.5 width))
                                        (fx/add (fx/multiply halo width) 1.0e-4)))]
    (fx/multiply (fx/clamp raw) (fx/subtract 1.0 (ir/at-least raw 1.0)))))

(defn- bloom-keyhole
  "The legacy keyhole, as `tolglow.fx/bloom` really drew it: the window and
  everything past the halo keep the lighting beneath; across the halo it
  fades toward black by `halo-level` times 1 - `keyhole-opacity`, at most
  20%, darkest at the band's edge. `strength` (`:alpha`) scales that."
  [id {:keys [name targets params]} halo strength]
  (look id {:name name :targets targets :params params :layer (filter-layer :multiply) :post-effect? true}
        (fx/color (fx/multiply [1.0 1.0 1.0]
                               (fx/subtract 1.0 (fx/multiply halo (- 1.0 keyhole-opacity) strength))))))

(defn bloom
  "`tolglow.cue/bloom`: a band of `color` sweeping out from the centre of the
  group (all fixtures when `group` is nil), placed by an oscillator of
  `param-type` between `:min` and `:max`. Options as the legacy builder:
  `:halo?` adds a `:halo` variable (0.15 widths; without it the halo is the
  bloom's 0.5), `:keyhole?` makes it a window onto the lighting beneath,
  `:mods?` adds the mod knobs, which the legacy bloom never read. A black
  bloom darkens what is beneath."
  [id group color {:keys [param-type halo? keyhole? mods?] :or {param-type "sine"}}]
  (let [targets (rig/resolve-name group)
        d (distance targets)
        halo (if halo? (p :halo) default-halo)
        fraction (oscillator param-type)
        params (cond-> (merge (oscillator-params param-type) {:width [0.25 0.0 1.0] :alpha alpha})
                 halo? (assoc :halo [0.15 0.0 1.0])
                 mods? (merge mod-params)
                 (not keyhole?) (assoc :color (fx/parameter (colors/rgb color))))
        spec {:name (str (if group (name group) "All") " bloom (" param-type ")") :targets targets
              :params params}]
    (cond
      keyhole? (bloom-keyhole id spec (halo-level d fraction (p :width) halo) (p :alpha))
      (= :black color) (bloom-darken id spec (p :color) (fx/multiply (band d fraction (p :width) halo) (p :alpha)))
      :else (bloom-light id spec (p :color) (fx/multiply (band d fraction (p :width) halo) (p :alpha))))))

(def bloom-mod
  "\"Bloom mod\" (`:bloom-tol`): a 0.2-wide band jumping to a random place in
  the nearer half every beat, in medium purple. Its mod knobs (degrees and
  percent) did nothing in the legacy bloom and do nothing here."
  (let [d (distance rig/all-fixtures)
        fraction (fx/multiply 0.5 (ir/random-steps (ir/accumulator :bloom 1.0) 0.25 (p :seed)))]
    (bloom-light :fx-bloom-mod
                 {:name "Bloom mod" :targets rig/all-fixtures
                  :params {:color (fx/parameter (colors/rgb :mediumpurple))
                           :hue-mod [50.0 -180.0 180.0] :lightness-mod [-5.0 -50.0 50.0]
                           :saturation-mod [10.0 -50.0 50.0] :seed [0.0 0.0 9999.0]}}
                 (p :color)
                 (band d fraction 0.2 default-halo))))

(def bloom-stripe
  "\"Bloom stripe 2\" (`:bloom-stripe-2`): a sine-swept band in sea green, its
  width a new random value between 0.02 and 0.2 every beat, and the whole
  effect as bright as the band is far out. The mod knobs do nothing, as in
  the legacy bloom."
  (let [d (distance rig/all-fixtures)
        fraction (ir/lerp (p :min) (p :max) (ir/unit-sine (ir/accumulator :bloom (ir/ratio))))
        width (ir/lerp 0.02 0.2 (ir/random-steps (ir/accumulator :width 1.0) 0.25 (p :seed)))]
    (bloom-light :fx-bloom-stripe-2
                 {:name "Bloom stripe 2" :targets rig/all-fixtures
                  :params (merge beats-cycles {:min [0.0 0.0 1.0] :max [1.0 0.0 1.0] :seed [0.0 0.0 9999.0]
                                               :color (fx/parameter (colors/rgb :seagreen))}
                                 mod-params)}
                 (p :color)
                 (fx/multiply (band d fraction width default-halo) fraction))))

(def bloom-keyhole-sine
  "\"Bloom keyhole\" (`:bloom-keyhole`): a sine-swept 0.3-wide window onto the
  lighting beneath."
  (let [d (distance rig/all-fixtures)]
    (bloom-keyhole :fx-bloom-keyhole
                   {:name "Bloom keyhole" :targets rig/all-fixtures
                    :params (merge beats-cycles {:min [0.0 0.0 1.0] :max [1.0 0.0 1.0] :width [0.3 0.0 1.0]})}
                   (halo-level d (oscillator "sine") (p :width) default-halo) 1.0)))

(def bloom-reverse
  "`:bloom-reverse-tol`, a held pad: a black band at `:fraction`, which the
  pad's velocity set, darkening the lighting beneath."
  (let [d (distance rig/all-fixtures)]
    (bloom-darken :fx-bloom-reverse
                  {:name "Bloom reverse" :targets rig/all-fixtures
                   :params {:fraction (fx/parameter 1.0 {:bounds [0.0 1.0] :control/axis :strike})
                            :width [0.25 0.0 1.0]}}
                  [0.0 0.0 0.0] (band d (p :fraction) (p :width) default-halo))))

;; ---------------------------------------------------------------- confetti

(def ^:private confetti-ages
  "Steps looked back, in layers of at most eight: a flake shows for its
  duration plus the beat it was born on, so up to 17 steps. One expression
  for all of them would pass the compiler's 4096-node limit."
  [(range 16 15 -1) (range 15 7 -1) (range 7 -1 -1)])

(def confetti
  "`tolglow.fx/confetti` through `tolglow.cue/confetti`: every beat between
  `:min-add` and `:max-add` heads take a flake, all of one hue and each with
  its own lightness, held for the beat it was born on plus `:min-dur` to
  `:max-dur` beats. As in the legacy code the hue and saturation knobs barely
  matter: the hue (degrees on the page, read as turns) wraps to a random one
  and saturation sits at the 0.75 cap. Newer flakes cover older ones. A head
  takes a flake with probability flakes / heads, so the count per beat varies
  around the drawn number. Draws hash the head, the beat and `:seed`. Older
  layers sit beneath, blended by maximum."
  (let [n (double (count rig/all-fixtures))
        step (ir/floor ir/beat)
        flake (fn [age]
                (let [born (fx/subtract step age)
                      shared (fn [salt] (ir/noise (fx/multiply born 3.17) (fx/multiply (p :seed) 0.618) salt))
                      own (fn [salt] (ir/noise head-hash (fx/multiply born 3.17) (fx/multiply (p :seed) 0.618) salt))
                      spread (fn [low high salt]
                               (fx/add (p low) (ir/floor (fx/multiply (shared salt) (fx/add 0.999 (ir/maximum (fx/subtract (p high) (p low)) 0.0))))))
                      count (spread :min-add :max-add 1.1)
                      duration (fx/add (p :min-dur)
                                       (ir/floor (fx/multiply (own 2.2) (fx/add 0.999 (ir/maximum (fx/subtract (p :max-dur) (p :min-dur)) 0.0)))))
                      alive (fx/multiply (ir/at-least (fx/divide count n) (fx/add (own 0.0) 1.0e-9))
                                         (ir/at-least duration age))
                      ;; Legacy passed the hue straight to thi.ng's hsla, which reads it in
                      ;; turns, so the page's degrees wrap to a random hue. Saturation was
                      ;; clamped to [0,1] (the page's percents all reach 1), then capped at
                      ;; `colors/saturation-cap` by `color/create`.
                      color (hsl-rgb (ir/fract (ir/lerp (p :min-hue) (p :max-hue) (shared 3.3)))
                                     (ir/minimum colors/saturation-cap
                                                 (fx/clamp (ir/lerp (fx/clamp (p :min-sat)) (fx/clamp (p :max-sat)) (own 4.4))))
                                     (fx/add 0.38 (fx/multiply 0.25 (own 5.5))))]
                  [alive color]))
        layer (fn [ages]
                (fx/color (reduce (fn [beneath age]
                                    (let [[alive flake-color] (flake (double age))]
                                      (fx/mix beneath flake-color alive)))
                                  (fx/constant [0.0 0.0 0.0]) ages)
                          {:blend :max}))]
    (apply look :fx-confetti
          {:name "Confetti" :targets rig/all-fixtures
           :params {:min-add [1.0 1.0 4.0] :max-add [4.0 1.0 8.0] :min-dur [1.0 1.0 16.0] :max-dur [4.0 1.0 16.0]
                    :min-sat [30.0 0.0 100.0] :max-sat [70.0 0.0 100.0]
                    :min-hue [210.0 0.0 360.0] :max-hue [260.0 0.0 360.0] :seed [0.0 0.0 9999.0]}}
           (map layer confetti-ages))))

;; --------------------------------------------------------------- stripes

(defn- stripe-groups
  "`tolglow.fx/stripes` with tolerance 0: all fixtures fall into columns by
  exact X, and column i joins stripe i mod `n`. Returns fixture IDs per stripe."
  [n]
  (let [columns (vec (sort (distinct (map (comp first rig/position) rig/all-fixtures))))]
    (vec (for [i (range n)]
           (vec (filter #(= i (mod (.indexOf ^java.util.List columns (first (rig/position %))) n)) rig/all-fixtures))))))

(defn- stripe-weights
  "Weight of each of `n` values for stripe `i` at the step-faded index: stripe
  i shows value (step - i) mod n, crossing to the next over `:fade`."
  [n i]
  (let [index (ir/step-fade (ir/accumulator :stripe (ir/ratio) {:from :launch}) (p :fade))
        w (ir/wrap (fx/subtract index (double i)) (double n))]
    (vec (for [j (range n)]
           (if (zero? j) (fx/add (ir/select w 0.0) (ir/select w (double n))) (ir/select w (double j)))))))

(defn- weighted [weights values]
  (apply fx/add (map fx/multiply weights values)))

(defn pinstripe
  "`tolglow.cue/pinstripe`: columns of heads alternate the colours, the
  pattern moving one column per `beats / cycles` beats."
  [id color-names]
  (let [n (count color-names)
        keys (mapv #(keyword (str "color-" (inc %))) (range n))]
    (apply look id
           {:name (str "Pinstripe " n) :targets rig/all-fixtures
            :params (merge beats-cycles {:fade [0.0 0.0 1.0] :alpha alpha}
                           (zipmap keys (map (comp fx/parameter colors/rgb) color-names)))}
           (for [[i ids] (map-indexed vector (stripe-groups n)) :when (seq ids)]
             (fx/color (fx/multiply (weighted (stripe-weights n i) (map p keys)) (p :alpha))
                       {:targets ids})))))

(defn stripe
  "`tolglow.cue/stripe`: the moving heads in alternate columns point in
  alternate pan/tilt directions (degrees, Afterglow's show-space convention),
  swapping every `beats / cycles` beats from launch. `cue/stripe` ignored
  the values its page passed and always used tilt 10 and 45, so both stripe
  pads get those."
  [id label pan-tilts]
  (let [n (count pan-tilts)
        moving (set rig/moving-heads)]
    (apply look id
           {:name label :targets rig/moving-heads :params (merge beats-cycles {:fade [0.0 0.0 1.0]})}
           (for [[i ids] (map-indexed vector (stripe-groups n))
                 :let [ids (filterv moving ids)] :when (seq ids)
                 :let [weights (stripe-weights n i)]]
             (fx/output :direction (ir/pan-tilt-direction (weighted weights (map first pan-tilts))
                                                          (weighted weights (map second pan-tilts)))
                        {:targets ids})))))

;; ------------------------------------------------------------------- page

(defn- code
  "A code pad: it ran Clojure, which a cue cannot. `reason` names what
  replaces it."
  [at label reason]
  (skip at (str "tolglow.cue/code \"" label "\"") (str "Code cue: " reason)))

(def ^:private no-strips "The gig rig has no LED strips or tube.")

(def effects-page
  "Cells of `tolglow.page/effects` (page [0 2] of the legacy grid)."
  (let [prio (fn [n m] (assoc m :priority n))
        purple (sparkle-color :purple [{:h 0.30} {:s -0.20}])
        red (sparkle-color :red [{:s -0.30}])
        blue (sparkle-color :blue [{:l -0.20}])
        sparkle-blue (sparkle :fx-sparkle-blue blue)]
    [(code [2 0] "Reset metronome"
           (str "it restarted the metronome on beat 1. No Tolglow command sets the beat: "
                ":transport/set takes only :bpm, :playing? and :meter. An external MIDI clock's "
                "Start restarts the beat at 0."))
     (code [1 0] "Randomize Cue Vars"
           (str "it randomized every variable of every running cue. Cue variations replace it one cue "
                "at a time: the variation pads (:cue-variation/apply, tolglow.authoring.cue-variations) "
                "offer seeded parameter choices for a running cue. Nothing randomizes all cues at once."))
     (code [1 1] "Randomize Cue Colors"
           (str "it randomized the colour variables of every running cue. Cue variations "
                "(:cue-variation/apply) offer colour choices for one running cue; nothing limits "
                "them to colours or applies them to every cue."))
     (code [1 2] "Randomize Cue Alpha"
           (str "it randomized every running cue's alpha. Set an instance's opacity with "
                ":instance/opacity-set; nothing randomizes opacities."))
     (code [1 4] "Randomize each bar"
           (str "it hooked the randomizer to every bar. No Tolglow command runs on the bar; "
                "none replaces it."))
     (code [1 5] "Randomize colors beat"
           (str "it hooked colour randomizing to every beat. No Tolglow command runs on the beat; "
                "none replaces it."))
     (code [3 1] "Reload Cues"
           (str "it rebuilt every legacy page from code. Tolglow cues are registry data: republish a "
                "definition with :registry/publish (running cues with :reload-policy :preserve-state "
                "follow it), or rebuild this show with tolglow.legacy-show/model."))
     (code [3 2] "Clear FX"
           (str "it ended every running effect. Studio's \"End every running cue\" (:show/end-all, "
                "an :instance/end per instance) or the Push 3 Stop Clip button does this."))
     (code [3 3] "Clear errthin"
           (str "it ended every effect and emptied the cue grid. End every running cue as for "
                "Clear FX; nothing empties the grid (delete cues with :cue/delete, pages with :page/delete)."))
     (cell [7 6] (sparkle :fx-sparkle-purple purple)
           (prio 20 {:name "Sparkle purple" :color purple :tags [:color] :effect-key :sparkle})
           "tolglow.cue/sparkle nil, (color/s -0.20 (color/h 0.30 :purple))")
     (cell [7 5] (sparkle :fx-sparkle-red red)
           (prio 20 {:name "Sparkle red" :color red :tags [:color] :effect-key :sparkle})
           "tolglow.cue/sparkle nil, (color/s -0.30 :red)")
     (cell [7 4] sparkle-blue
           (prio 20 {:name "Sparkle blue" :color blue :tags [:color] :effect-key :sparkle})
           "tolglow.cue/sparkle nil, (color/l -0.20 :blue)")
     (cell [7 3] sparkle-blue
           (prio 20 {:name "Sparkle blue 2" :color blue :tags [:color] :effect-key :sparkle})
           "tolglow.cue/sparkle nil, (color/l -0.20 :blue), :param-type \"sine\" (unused)"
           {:cue-suffix "-2"})
     (cell [0 7] (bloom :fx-bloom-moving-mini :moving-mini :green {})
           (prio 20 {:name "Bloom minis" :color :green :tags [:color] :effect-key :moving-mini-bloom})
           "tolglow.cue/bloom :moving-mini, :green")
     (skip [0 6] "tolglow.cue/bloom :strip, :blue, :keyhole? true" no-strips)
     (skip [0 5] "tolglow.cue/bloom :tube, :blue, :param-type \"sawtooth\"" no-strips)
     (cell [0 4] (bloom :fx-bloom-random-halo nil :orange {:halo? true :param-type "random"})
           (prio 20 {:name "Bloom random halo" :color :orange :tags [:color] :effect-key :bloom})
           "tolglow.cue/bloom nil, :orange, :halo? true, :param-type \"random\"")
     (cell [0 3] (bloom :fx-bloom-halo-mods nil :yellow {:halo? true :mods? true})
           (prio 20 {:name "Bloom halo mods" :color :yellow :tags [:color] :effect-key :bloom})
           "tolglow.cue/bloom nil, :yellow, :halo? true, :mods? true")
     (cell [0 2] (bloom :fx-bloom-keyhole-mods nil :orange {:mods? true :keyhole? true})
           (prio 20 {:name "Bloom keyhole mods" :color :orange :tags [:color] :effect-key :bloom})
           "tolglow.cue/bloom nil, :orange, :mods? true, :keyhole? true")
     (cell [0 1] (bloom :fx-bloom-held-halo nil :purple {:halo? true :param-type "held"})
           (prio 20 {:name "Bloom held halo" :color :purple :tags [:color] :effect-key :bloom})
           "tolglow.cue/bloom nil, :purple, :halo? true, :param-type \"held\"")
     (cell [0 0] (bloom :fx-bloom-black nil :black {})
           (prio 20 {:name "Bloom black" :color :black :tags [:color] :effect-key :bloom})
           "tolglow.cue/bloom nil, :black")
     (cell [6 7] (bloom :fx-bloom-keyhole-held nil :purple {:keyhole? true})
           (prio 1000 {:name "Bloom keyhole (held)" :color :purple :tags [:color] :effect-key :bloom})
           "tolglow.cue/bloom nil, :purple, :held true, :keyhole? true, :priority 1000")
     (skip [6 4] "cue :bloom-link2-strip, tolglow.fx/bloom ledstrips" no-strips)
     (cell [6 0] bloom-mod (prio 2001 {:name "Bloom mod" :color :seagreen :tags [:color] :effect-key :bloom-tol})
           "cue :bloom-tol, tolglow.fx/bloom (all-fixtures) :fraction (param/rng :max 0.5) :width 0.2")
     (skip [6 1] "cue :bloom-stripe, tolglow.fx/bloom ledstrips" no-strips)
     (cell [6 2] bloom-stripe (prio 1012 {:name "Bloom stripe 2" :color :orange :tags [:color] :effect-key :bloom-stripe-2})
           "cue :bloom-stripe-2, tolglow.fx/bloom (all-fixtures), random width, alpha from fraction")
     (cell [7 2] bloom-keyhole-sine (prio 2001 {:name "Bloom keyhole" :color :green :tags [:color] :effect-key :bloom-keyhole})
           "cue :bloom-keyhole, tolglow.fx/bloom (all-fixtures) :keyhole? true")
     (cell [5 0] bloom-reverse
           (prio 1002 {:name "Bloom reverse" :color :black :tags [:color] :launch-mode :held :effect-key :bloom-reverse-tol})
           "cue :bloom-reverse-tol, tolglow.fx/bloom (all-fixtures) :color :black, held")
     (skip [5 1] "cue :bloom-link-strip-tol, tolglow.fx/bloom ledstrips :color :black" no-strips)
     (cell [5 4] confetti (prio 10 {:name "Confetti" :color :red :tags [:color] :params {:seed 0.0} :effect-key :confetti})
           "tolglow.cue/confetti nil, :aim? false (via cue/put)")
     (cell [5 5] confetti (prio 10 {:name "Confetti 2" :color :red :tags [:color] :params {:seed 1.0} :effect-key :confetti})
           "tolglow.cue/confetti nil (via cue/put)" {:cue-suffix "-2"})
     (cell [5 6] confetti (prio 10 {:name "Confetti 3" :color :red :tags [:color] :params {:seed 2.0} :effect-key :confetti})
           "tolglow.cue/confetti nil (via cue/put; covers :bloom-link)" {:cue-suffix "-3"})
     (cell [5 7] confetti (prio 10 {:name "Confetti 4" :color :orangered :tags [:color] :params {:seed 3.0} :effect-key :confetti})
           "tolglow.cue/confetti nil, :color :orangered (via cue/put)" {:cue-suffix "-4"})
     (cell [4 1] (stripe :fx-stripe-tilt "Stripe tilt" [[0.0 10.0] [0.0 45.0]])
           (prio 0 {:name "Stripe tilt" :color :aquamarine :tags [:movement] :effect-key :stripe})
           "tolglow.cue/stripe nil, pan/tilt [0 10] [0 45]")
     (cell [4 2] (stripe :fx-stripe-pan "Stripe pan" [[0.0 10.0] [0.0 45.0]])
           (prio 0 {:name "Stripe pan" :color :aquamarine :tags [:movement] :effect-key :stripe})
           "tolglow.cue/stripe nil, pan/tilt [-30 0] [30 0]")
     (cell [4 3] (pinstripe :fx-pinstripe-2 [:blue :red])
           (prio 0 {:name "Pinstripe 2" :color :blue :tags [:color] :effect-key :pinstripe})
           "tolglow.cue/pinstripe nil, [\"blue\" \"red\"]")
     (cell [4 4] (pinstripe :fx-pinstripe-3 [:indianred :khaki :cadetblue])
           (prio 0 {:name "Pinstripe 3" :color :indianred :tags [:color] :effect-key :pinstripe})
           "tolglow.cue/pinstripe nil, [\"indianred\" \"khaki\" \"cadetblue\"]")
     (cell [4 5] (pinstripe :fx-pinstripe-4 [:lightpink1 :orchid2 :white :lightsalmon1])
           (prio 0 {:name "Pinstripe 4" :color :lightpink1 :tags [:color] :effect-key :pinstripe})
           "tolglow.cue/pinstripe nil, [\"lightpink1\" \"orchid2\" \"white\" \"lightsalmon1\"]")]))
