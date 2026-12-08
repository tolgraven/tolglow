(ns tolglow.legacy-show.movement
  "The legacy movement page and the four pointing pages (`tolglow.page/movement`
  and `tolglow.page/pointing`) as native effects on the 2023 gig rig (#1483).

  Each cell is a map: `:at` is the legacy `[x y]` within the 8x8 page (y 0 at
  the bottom, as on the Push), `:effect` the native definition, `:cue` the cue
  fields, and `:legacy` the source it restates. A cell the gig rig cannot play
  has `:skip` with the reason instead of an effect.

  Legacy cue variables keep their names, defaults and ranges as parameters. A
  `beats`/`cycles` pair sets the period in beats (`bars`/`cycles` in bars).
  Aim points take legacy coordinates: Z is measured from the main truss and
  moved by `rig/stage-shift` into the rig's centred room."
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

(defn- head-x [id] (first (rig/position id)))

(defn- index-of [coll item] (first (keep-indexed #(when (= item %2) %1) coll)))

(def ^:private level-dmx
  "The legacy `:level-dmx` variable (200 of 255) as a unit level."
  [(/ 200.0 255.0) 0.0 1.0])

(def ^:private beats-cycles {:beats [4.0 1.0 32.0] :cycles [1.0 1.0 8.0]})

(defn- raw-pan-tilt
  "Per-head pan and tilt outputs from degree expressions relative to each
  head's calibrated home, as Afterglow's `pan-tilt-effect` did."
  [ids pan-fn tilt-fn]
  (mapcat (fn [id]
            [(fx/output :pan (ir/calibrated (rig/calibration id :pan) (pan-fn id)) {:targets [id]})
             (fx/output :tilt (ir/calibrated (rig/calibration id :tilt) (tilt-fn id)) {:targets [id]})])
          ids))

;; ------------------------------------------------------------ movement page

(defn sweep
  "`tolglow.cue/sweep` (the `sweep-column` pads): a bar of light travels across
  the group by X. `shape` is the oscillator that places it. The legacy pads
  showed width, level and fade knobs, but `tolfx/sweep` never read them and
  ran its own defaults (width 0.1, full level, fade on); those are the
  defaults here, and the knobs work."
  [shape group]
  (let [targets (rig/resolve-name group)
        [lo hi] (rig/x-span targets)
        span (- hi lo)
        phase (fx/add (ir/accumulator :sweep (ir/ratio)) (p :phase))
        v (case shape
            :saw (ir/unit-saw phase)
            :triangle (ir/unit-triangle phase)
            :random (ir/random-steps phase (p :fade-fraction) (p :seed)))
        centre (fx/add lo (fx/multiply span (ir/lerp (p :min) (p :max) v)))
        reach (fx/add (fx/multiply 0.5 span (p :width)) 1.0e-4)
        inside (fx/subtract reach (ir/absolute (fx/subtract centre ir/x)))]
    (look (keyword (str "sweep-" (name shape) "-" (name group)))
          {:name (str (name group) " sweep (" (name shape) ")") :targets targets
           :params (cond-> (merge beats-cycles
                                  {:min [0.0 0.0 1.0] :max [1.0 0.0 1.0] :width [0.1 0.0 1.0]
                                   :level [1.0 0.0 1.0] :fade [1.0 0.0 1.0] :phase [0.0 0.0 1.0]})
                     (= :random shape) (assoc :fade-fraction [0.25 0.0 1.0] :seed [0.0 0.0 9999.0]))}
          (fx/intensity (fx/multiply (p :level) (ir/at-least inside 0.0)
                                     (fx/mix 1.0 (fx/divide inside reach) (p :fade)))))))

(def moving-cross
  "\"Moving Cross\": a dimmer chase over each legacy moving head name in turn.
  `:moving-3` was never patched at the gig, so its step stays dark."
  (let [names rig/legacy-moving-names
        n (double (count names))
        step (ir/step-fade (ir/accumulator :step (ir/ratio) {:from :launch}) (p :fade-fraction))]
    (apply look :moving-cross
           {:name "Moving Cross" :targets rig/moving-heads
            :params (merge beats-cycles {:level level-dmx :fade-fraction [0.25 0.0 1.0]})}
           (for [[i legacy-name] (map-indexed vector names)
                 :let [ids (rig/resolve-name legacy-name)]
                 :when (seq ids)
                 :let [w (ir/wrap (fx/subtract step (double i)) n)]]
             (fx/intensity (fx/multiply (p :level) (ir/maximum (ir/select w 0.0) (ir/select w n)))
                           {:targets ids})))))

(def aim-fan
  "`tolglow.fx/aim-fan`: aim at a reference point, then push each beam out by
  its own X/Y distance from it times `:x-scale`/`:y-scale`. Positive scales fan
  out; negative ones cross over."
  (look :aim-fan
        {:name "Aim fan" :targets rig/moving-heads
         :params {:x-scale [1.0 -5.0 5.0] :y-scale [5.0 -10.0 10.0] :z [4.0 0.0 20.0]
                  :y [(:rig rig/venue) -10.0 10.0] :x [0.0 -10.0 10.0]}}
        (fx/aim (fx/xyz (fx/add ir/x (fx/multiply (fx/subtract ir/x (p :x)) (p :x-scale)))
                        (fx/add ir/y (fx/multiply (fx/subtract ir/y (p :y)) (p :y-scale)))
                        (fx/add (p :z) rig/stage-shift)))))

(def twirl
  "`tolglow.fx/twirl`: point each head from a reference point through a spot
  `:radius` above itself that rotates about Z, phase offset by head X."
  (let [[lo hi] (rig/x-span rig/moving-heads)
        angle (fx/multiply ir/tau (ir/unit-saw (fx/add (ir/accumulator :twirl (ir/ratio))
                                                       (fx/divide (fx/subtract ir/x lo) (- hi lo)))))]
    (look :twirl
          {:name "Twirl" :targets rig/moving-heads
           :params (merge beats-cycles
                          {:radius [0.25 0.0 10.0] :z [-1.0 -10.0 10.0]
                           :y [(:rig rig/venue) -10.0 10.0] :x [0.0 -10.0 10.0]})}
          (fx/output :direction
                     (fx/xyz (fx/subtract (fx/subtract ir/x (fx/multiply (p :radius) (ir/sin angle))) (p :x))
                             (fx/subtract (fx/add ir/y (fx/multiply (p :radius) (ir/cos angle))) (p :y))
                             (fx/subtract ir/z (fx/add (p :z) rig/stage-shift)))))))

(def can-can
  "`tolglow.fx/can-can` (the `:move-all` pads): pan and tilt sines per head,
  tilt four times slower, each head phase-shifted by `:stagger` times its
  place in the legacy moving list. The legacy `:spread` was never wired to a
  per-head offset; here it adds degrees of pan per place from the centre."
  (let [names rig/legacy-moving-names
        n (count names)
        place (fn [id] (index-of names id))
        period (fx/divide (p :bars) (ir/maximum (p :cycles) 1.0e-3))
        pan-cycles (ir/accumulator :pan period {:unit :bars})
        tilt-cycles (ir/accumulator :tilt (fx/multiply 4.0 period) {:unit :bars})
        phase (fn [id] (fx/multiply (p :stagger) (/ (double (place id)) n)))
        offset (fn [id] (fx/multiply (p :spread) (- (place id) (/ (dec n) 2.0))))]
    (apply look :can-can
           {:name "Can-can" :targets (vec (mapcat rig/resolve-name names))
            :params {:bars [2.0 1.0 16.0] :cycles [1.0 1.0 8.0] :stagger [0.5 0.0 4.0]
                     :spread [0.0 -45.0 45.0]
                     :pan-min [0.0 -180.0 180.0] :pan-max [0.0 -180.0 180.0]
                     :tilt-min [-60.0 -180.0 180.0] :tilt-max [100.0 -180.0 180.0]}}
           (raw-pan-tilt (vec (mapcat rig/resolve-name names))
                         (fn [id] (fx/add (offset id)
                                          (ir/lerp (p :pan-min) (p :pan-max)
                                                   (ir/unit-sine (fx/add pan-cycles (phase id))))))
                         (fn [id] (ir/lerp (p :tilt-min) (p :tilt-max)
                                           (ir/unit-sine (fx/add tilt-cycles (phase id)))))))))

(defn- phrase-can-can-angles
  "The page's inline can-can: pan swings over a phrase, tilt bounces over a
  bar staggered across the whole rig's X, as `util/x-phase` did."
  []
  (let [[lo hi] (rig/x-span rig/all-fixtures)
        pan (ir/lerp (p :pan-min) (p :pan-max)
                     (ir/unit-triangle (fx/divide ir/beat 16.0)))
        tilt (fn [x] (ir/lerp (p :tilt-min) (p :tilt-max)
                              (ir/unit-triangle (fx/add (fx/divide ir/beat 4.0)
                                                        (fx/divide (fx/subtract x lo) (- hi lo))))))]
    [pan tilt]))

(def ^:private phrase-can-can-params
  {:pan-min [-90.0 -180.0 180.0] :pan-max [90.0 -180.0 180.0]
   :tilt-min [-90.0 -180.0 180.0] :tilt-max [0.0 -180.0 180.0]})

(def can-can-direction
  "\"Can Can\": the phrase/bar can-can as a direction in show space."
  (let [[pan tilt] (phrase-can-can-angles)]
    (look :can-can-direction
          {:name "Can Can" :targets rig/moving-heads :params phrase-can-can-params}
          (fx/output :direction (ir/pan-tilt-direction pan (tilt ir/x))))))

(def can-can-pan-tilt
  "\"P/T Can Can\": the same angles sent raw to each head's pan and tilt."
  (let [[pan tilt] (phrase-can-can-angles)]
    (apply look :can-can-pan-tilt
           {:name "P/T Can Can" :targets rig/moving-heads :params phrase-can-can-params}
           (raw-pan-tilt rig/moving-heads (constantly pan) #(tilt (head-x %))))))

(def circle-chain
  "`tolglow.fx/circle-chain` on the ceiling: every `:bars` a new circle appears
  at a random spot and the heads pass the circles along from right to left,
  each tracing its own. The legacy random spot is a hash of the step and
  `:seed`."
  (let [{:keys [left right rear]} (:wall rig/venue)
        front 0.5 ceiling 4.0
        heads (vec (sort-by head-x rig/moving-heads))
        n (count heads)
        cycles (ir/accumulator :circle (p :bars) {:unit :bars})
        step (ir/floor cycles)
        spot (fn [k salt] (ir/noise (fx/multiply 12.9898 k) (fx/multiply 78.233 (p :seed)) salt))]
    (apply look :circle-chain
           {:name "Moving Circles" :targets heads
            :params {:bars [2.0 1.0 16.0] :radius [1.0 0.1 2.0] :stagger [0.0 0.0 2.0]
                     :seed [0.0 0.0 9999.0]}}
           (for [[i id] (map-indexed vector heads)
                 :let [k (fx/add step (double (- i (dec n))))
                       theta (fx/multiply ir/tau (fx/add (ir/fract cycles) (fx/multiply (p :stagger) (double i))))]]
             (fx/aim (fx/xyz (fx/add (+ left) (fx/multiply (- right left) (spot k 0.0))
                                     (fx/multiply (p :radius) (ir/cos theta)))
                             ceiling
                             (fx/add (+ front rig/stage-shift) (fx/multiply (- rear front) (spot k 0.37))
                                     (fx/multiply (p :radius) (ir/sin theta))))
                     {:targets [id]})))))

(def crossover
  "`tolglow.fx/crossover-chase`: one step at a time each head turns to
  `:cross-color` and aims just in front of the next head along, until all
  cross; then all aim at a centre point in `:end-color`, then a blank step.
  Steps crossfade over `:fade-fraction` and the chase starts on its first
  step at launch. The legacy blank and not-yet-taken steps left heads to the
  cues beneath; here a head not yet taken stays dark, aimed at the floor
  1.5 m in front of itself, and the blank step is dark."
  (let [ids (vec (mapcat rig/resolve-name rig/legacy-moving-names))
        n (count ids)
        steps (+ n 2)
        cycles (ir/accumulator :stage (p :beats) {:from :launch})
        blend (fn [f] (ir/stage-blend cycles steps (p :fade-fraction) f))
        ending (fn [stage] (ir/select stage (double n)))
        crossed (fn [i stage] (fx/multiply (ir/at-least stage (double i))
                                           (fx/subtract 1.0 (ir/at-least stage (double n)))))
        end-point [0.0 0.0 (+ 2.5 rig/stage-shift)]]
    (apply look :crossover
           {:name "Crossover" :targets ids
            :params {:beats [4.0 1.0 32.0] :fade-fraction [0.25 0.0 1.0]
                     :cross-color (fx/parameter (colors/rgb :orangered))
                     :end-color (fx/parameter (colors/rgb :seagreen))}}
           (concat
            (for [[i id] (map-indexed vector ids)
                  :let [[hx _ hz] (rig/position id)
                        [nx] (rig/position (ids (mod (inc i) n)))
                        rest-point [hx 0.0 (+ hz 1.5)]
                        cross-point [nx 0.0 (+ 0.2 rig/stage-shift)]]]
              (fx/aim (blend (fn [stage]
                               (fx/mix (fx/mix rest-point cross-point (crossed i stage))
                                       end-point (ending stage))))
                      {:targets [id]}))
            (for [[i id] (map-indexed vector ids)]
              (fx/color (blend (fn [stage]
                                 (fx/add (fx/multiply (p :cross-color) (crossed i stage))
                                         (fx/multiply (p :end-color) (ending stage)))))
                        {:targets [id]}))
            [(fx/intensity (blend (fn [stage] (fx/subtract 1.0 (ir/at-least stage (double (inc n))))))
                           {:targets ids})]))))

(def gather-orbit
  "New, from Joen's description (Dec 8): the heads hold a spread line, join on
  one point, circle around each other, then spread back out, and repeat.
  Each of the four parts lasts `:bars`. The meeting point defaults to the air
  in front of the truss, which the truss heads reach looking down and the
  floor heads looking up."
  (let [heads (vec (sort-by head-x rig/moving-heads))
        n (count heads)
        cycle (ir/accumulator :gather (fx/multiply 4.0 (p :bars)) {:unit :bars})
        u (fx/multiply 4.0 (ir/fract cycle))
        part (fn [k] (fx/clamp (fx/subtract u (double k))))
        join (fx/subtract (ir/smooth (part 1)) (ir/smooth (part 3)))
        orbit (part 2)
        radius (fx/multiply (p :radius) (ir/sin (fx/multiply Math/PI orbit))
                            (fx/subtract 1.0 (ir/at-least u 3.0)))
        centre [(p :x) (p :y) (fx/add (p :z) rig/stage-shift)]]
    (apply look :gather-orbit
           {:name "Gather & orbit" :targets heads
            :params {:bars [2.0 0.5 16.0] :spread [1.6 0.0 5.0] :radius [1.2 0.0 4.0]
                     :turns [1.0 0.25 4.0] :x [0.0 -5.0 5.0] :y [2.0 -2.0 4.0] :z [3.0 -2.0 8.0]}}
           (for [[i id] (map-indexed vector heads)
                 :let [place (- i (/ (dec n) 2.0))
                       theta (fx/multiply ir/tau (fx/add (fx/multiply (p :turns) orbit) (/ (double i) n)))
                       spread-x (fx/add (centre 0) (fx/multiply (p :spread) place))]]
             (fx/aim (fx/xyz (fx/add (fx/mix spread-x (centre 0) join)
                                     (fx/multiply radius (ir/cos theta)))
                             (centre 1)
                             (fx/add (centre 2) (fx/multiply radius (ir/sin theta))))
                     {:targets [id]})))))

(def movement-page
  "Cells of `tolglow.page/movement` (page [4 1] of the legacy grid)."
  (let [prio (fn [n m] (assoc m :priority n))]
    [(cell [0 0] (sweep :saw :moving-mini)
           {:name "Sweep (saw)" :color :red :tags [:intensity] :effect-key :moving-mini-sweep}
           "tolglow.cue/sweep-column :moving-mini, \"sawtooth\"")
     (cell [0 1] (sweep :triangle :moving-mini)
           {:name "Sweep (triangle)" :color :red :tags [:intensity] :effect-key :moving-mini-sweep}
           "tolglow.cue/sweep-column :moving-mini, \"triangle\"")
     (cell [0 2] (sweep :random :moving-mini)
           {:name "Sweep (random)" :color :red :tags [:intensity] :effect-key :moving-mini-sweep}
           "tolglow.cue/sweep-column :moving-mini, \"random\"")
     (cell [1 2] moving-cross {:name "Moving Cross" :color :red :tags [:intensity] :effect-key :moving-dimmers}
           "tolglow.page/movement :moving-dimmers chase")
     (cell [3 1] aim-fan {:name "Aim fan" :color :blue :tags [:movement] :effect-key :movement :end-keys #{:move-moving}}
           "tolglow.fx/aim-fan via :movement cue")
     (cell [3 2] twirl {:name "Twirl" :color :green :tags [:movement] :effect-key :movement :end-keys #{:move-moving}}
           "tolglow.fx/twirl via :movement cue")
     (cell [3 3] can-can {:name "Can-can" :color :yellow :tags [:movement] :effect-key :move-all :end-keys #{:movement}}
           "tolglow.fx/can-can, :move-all cue")
     (cell [4 3] can-can {:name "Can-can 2" :color :yellow :tags [:movement] :effect-key :move-all :end-keys #{:movement}}
           "tolglow.fx/can-can, second :move-all cue" {:cue-suffix "-2"})
     (cell [3 4] circle-chain (prio 4 {:name "Moving Circles" :color :green :tags [:movement] :effect-key :moving-circles})
           "tolglow.fx/circle-chain, ceiling")
     (cell [3 5] crossover (prio 5 {:name "Crossover" :color :cyan :tags [:movement] :effect-key :crossover})
           "tolglow.fx/crossover-chase")
     (cell [4 0] can-can-direction {:name "Can Can" :color :white :tags [:movement] :effect-key :movement}
           "tolglow.page/movement inline direction can-can")
     (cell [4 1] can-can-pan-tilt {:name "P/T Can Can" :color :white :tags [:movement] :effect-key :movement}
           "tolglow.page/movement inline pan/tilt can-can")
     (skip [5 1] "afterglow function-cue :moving-speed :movement-speed"
           "The native runtime has no movement-speed attribute yet.")
     (cell [7 0] gather-orbit {:name "Gather & orbit" :color :dodgerblue :tags [:movement]}
           "new (Joen, 2026-12-08): spread, join, orbit each other, spread")]))

;; ----------------------------------------------------------- pointing pages

(def pointing-kinds
  "The legacy `pointing-data :type` entries and their page positions."
  {:aim {:page [2 0] :prefix "Aim" :vars [:x :y :z] :hue 0.0}
   :dir {:page [3 0] :prefix "Dir" :vars [:x :y :z] :hue -0.30}
   :pt {:page [4 0] :prefix "PT" :vars [:pan :tilt] :hue 0.30}
   :pt-raw {:page [5 0] :prefix "PT-raw" :vars [:pan :tilt] :hue 0.50}})

(def ^:private pointing-vars
  {:x [0.0 -10.0 10.0] :y [1.0 -2.0 10.0] :z [2.0 -5.0 10.0]
   :pan [0.0 -180.0 180.0] :tilt [0.0 -180.0 180.0]})

(def ^:private pointing-lfos
  "min max bars of the legacy `:lfo` entries."
  {:x [-2.0 2.0 4.0] :y [-2.0 2.0 3.0] :z [2.0 3.0 8.0] :pan [-90.0 90.0 4.0] :tilt [0.0 90.0 3.0]})

(def pointing-groups
  "Legacy pointing groups. A group's heads share one point, kept in show
  variables under `[:legacy-pointing kind group]`."
  [{:id :none :color :white :row 0}
   {:id :a :color :orangered :row 1}
   {:id :b :color :royalblue :row 3}])

(defn- pointing-output
  "Pointing output of `kind` for head `id` from expressions keyed by var."
  [kind id values]
  (let [{:keys [x y z pan tilt]} values]
    (case kind
      :aim [(fx/aim (fx/xyz x y (fx/add z rig/stage-shift)))]
      :dir [(fx/output :direction (fx/xyz x y z))]
      :pt [(fx/output :direction (ir/pan-tilt-direction pan tilt))]
      :pt-raw (raw-pan-tilt [id] (constantly pan) (constantly tilt)))))

(defn- variable [kind group k] {:op :variable :path [:legacy-pointing kind group k]})

(defn pointing-variables
  "Show variables the group pointing cues read, at their legacy start values.
  `:mirror-x`/`:mirror-y` are the group's flip (-1 mirrors), unmirrored until
  a flip cue (column 7) sets them while it runs, as the legacy transform
  variable effect did."
  []
  {:legacy-pointing
   (into {} (for [[kind {:keys [vars]}] pointing-kinds]
              [kind (into {} (for [group [:a :b]]
                               [group (merge (zipmap vars (map (comp first pointing-vars) vars))
                                             {:mirror-x 1.0 :mirror-y 1.0})]))]))})

(def flip-effect
  "The group flip cues' effect: it writes nothing; the cue's :variables set the
  group's mirror while it runs (#1523)."
  (fx/effect :pointing-flip {:name "Pointing flip" :targets []} (fx/intensity 0.0)))

(defn- mirrored
  "Values with the group's mirror applied, as the legacy transform did. Only
  aim and direction points were transformable; raw pan/tilt was not."
  [kind group values]
  (case kind
    (:aim :dir) (-> values
                    (update :x #(fx/multiply % (variable kind group :mirror-x)))
                    (update :y #(fx/multiply % (variable kind group :mirror-y))))
    :pt (-> values
            (update :pan #(fx/multiply % (variable kind group :mirror-x)))
            (update :tilt #(fx/multiply % (variable kind group :mirror-y))))
    :pt-raw values))

(defn pointing-effect
  "One head pointing by `kind`. `group` nil reads the cue's own parameters;
  otherwise the group's shared show variables, mirrored when `flip?`."
  [kind id group flip?]
  (let [{:keys [vars prefix]} (pointing-kinds kind)
        values (if group
                 (zipmap vars (map #(variable kind group %) vars))
                 (zipmap vars (map p vars)))
        values (if (and group flip?) (mirrored kind group values) values)]
    (apply look (keyword (str (name kind) "-" (name id) (when group (str "-" (name group)))
                              (when flip? "-flip")))
           {:name (str prefix " " (name id)
                       (when group (str " (" (.toUpperCase (name group)) (when flip? " flip") ")")))
            :targets [id]
            :params (if group {} (select-keys pointing-vars vars))}
           (pointing-output kind id values))))

(defn pointing-lfo
  "`tolglow.cue/pointing-lfo`: each pointing variable on its own sine."
  [kind id]
  (let [{:keys [vars prefix]} (pointing-kinds kind)
        k (fn [v suffix] (keyword (str (name v) "-" suffix)))
        values (into {} (for [v vars]
                          [v (ir/lerp (p (k v "min")) (p (k v "max"))
                                      (ir/unit-sine (fx/add (ir/accumulator v (p (k v "bars")) {:unit :bars})
                                                            (p (k v "phase")))))]))]
    (apply look (keyword (str (name kind) "-lfo-" (name id)))
           {:name (str prefix " LFO " (name id)) :targets [id]
            :params (into {} (for [v vars
                                   :let [[lo hi] (rest (pointing-vars v))
                                         [mn mx bars] (pointing-lfos v)]
                                   [suffix value] [["min" [mn lo hi]] ["max" [mx lo hi]]
                                                   ["bars" [bars 0.25 32.0]] ["phase" [0.0 0.0 1.0]]]]
                               [(k v suffix) value]))}
           (pointing-output kind id values))))

(defn- pointing-key
  "The legacy effect key of a head's pointing pads: `cue/pointing` keyed
  `<id>-<head>` and `cue/pointing-lfo` the lower-cased `<name-prefix>-<head>`,
  the same keyword, so every pad in a head's column ended the others."
  [kind head]
  (keyword (str (name kind) "-" (name head))))

(defn pointing-page
  "Cells of `tolglow.page/pointing` for `kind`: one column per legacy moving
  head, rows for the head alone (0), with group A (1, 2 flipped) and group B
  (3, 4 flipped), and its LFO on row 7. Column 7 held the group flip cues."
  [kind]
  (let [{:keys [hue]} (pointing-kinds kind)
        tint (fn [color extra] (colors/adjust (colors/adjust color {:h hue}) extra))]
    (vec
     (concat
      (for [[column legacy-name] (map-indexed vector rig/legacy-moving-names)
            {:keys [id color row]} pointing-groups
            flip? (if (= :none id) [false] [false true])
            :let [at [column (+ row (if flip? 1 0))]
                  legacy (str "tolglow.cue/pointing " legacy-name " " kind
                              (when (not= :none id) (str " group " (name id))) (when flip? " flip"))]]
        (if (empty? (rig/resolve-name legacy-name))
          (skip at legacy (str (name legacy-name) " was not patched at the 2023 gig."))
          (cell at (pointing-effect kind legacy-name (when (not= :none id) id) flip?)
                {:name (str (name legacy-name) (when (not= :none id) (str " " (.toUpperCase (name id))))
                            (when flip? " flip"))
                 :color (tint color (if flip? {:s -0.35} {})) :tags [:movement] :priority 20
                 :effect-key (pointing-key kind legacy-name)}
                legacy)))
      (for [[column legacy-name] (map-indexed vector rig/legacy-moving-names)
            :let [at [column 7] legacy (str "tolglow.cue/pointing-lfo " legacy-name " " kind)]]
        (if (empty? (rig/resolve-name legacy-name))
          (skip at legacy (str (name legacy-name) " was not patched at the 2023 gig."))
          (cell at (pointing-lfo kind legacy-name)
                {:name (str (name legacy-name) " LFO") :color :dodgerblue :tags [:movement] :priority 30
                 :effect-key (pointing-key kind legacy-name)}
                legacy)))
      (for [{:keys [id row]} (rest pointing-groups)
            [offset flip] [[0 "X"] [1 "XY"]]]
        (cell [7 (+ row offset)] flip-effect
              {:name (str (str/upper-case (name id)) " flip " flip) :color :white :tags [:movement]
               :effect-key (keyword (str (name kind) "-" (name id) "-transform"))
               :variables {[:legacy-pointing kind id :mirror-x] -1.0
                           [:legacy-pointing kind id :mirror-y] (if (= "XY" flip) -1.0 1.0)}}
              (str "tolglow.cue/pointing-transform group " (name id) " flip " flip)
              {:cue-suffix (str "-" (name kind) "-" (name id) "-" (str/lower-case flip))}))))))
