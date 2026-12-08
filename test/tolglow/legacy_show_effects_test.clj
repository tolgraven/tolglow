(ns tolglow.legacy-show-effects-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.effects :as fx]
            [tolglow.legacy-show :as legacy]
            [tolglow.legacy-show.colors :as colors]
            [tolglow.legacy-show.rig :as rig]
            [tolglow.registry :as registry]
            [tolglow.show :as show]))

(def ^:private model
  "The legacy show plus a pale-blue wash on every fixture at priority 0, for
  the cues that filter the lighting beneath them."
  (delay (-> (legacy/model)
             (update :registry registry/publish :effects
                     (fx/effect :test-base {:targets rig/all-fixtures} (fx/color [0.6 0.8 1.0]) (fx/intensity 1.0)))
             (update :registry registry/publish :cues
                     {:id :test-base :version 1 :effect-id :test-base :params {} :priority 0}))))

(def ^:private source {:adapter :repl :session-id "legacy-show-effects-test"})

(def ^:private cells (into {} (comp (filter #(= :effects (:page %))) (map (juxt :at identity))) legacy/cells))

(defn- cue [id] (get-in @model [:registry :cues id]))

(defn- run
  "Launch `cue-ids` (with `launch` options per ID) on a fresh runtime and
  return a snapshot at each of `times` ms."
  ([cue-ids times] (run cue-ids times {}))
  ([cue-ids times launch]
   (let [runtime (show/create-runtime {:model @model :workspace-options nil})]
     (try
       (let [receipts (mapv #(show/submit! runtime {:op :cue/launch :cue-id % :source source
                                                     :launch (get launch % {})})
                            cue-ids)
             snapshots (vec (for [t times] (do (show/tick! runtime t) (show/snapshot runtime))))]
         ;; The owner answers a launch on its next tick, so read receipts after ticking.
         (doseq [[id receipt] (map vector cue-ids receipts)]
           (is (= :accepted (:status (deref receipt 1000 :no-answer))) (str id)))
         snapshots)
       (finally (show/stop! runtime))))))

(defn- color [snapshot id] (get-in snapshot [:output :values id :emitted-color]))

(defn- faults [snapshots] (distinct (keep (comp :message :fault) (mapcat :instances snapshots))))

(def ^:private beat-ms (/ 60000.0 124))

(def ^:private filters
  "Cues that grade or darken the colour beneath; they run over the test wash."
  #{:fx-bloom-black :fx-bloom-keyhole :fx-bloom-keyhole-held :fx-bloom-keyhole-mods :fx-bloom-reverse})

(def ^:private static
  "Cues whose band never moves: the held bloom sits at `:min`, the reverse
  bloom at the `:fraction` its pad's velocity set."
  #{:fx-bloom-held-halo :fx-bloom-reverse})

(deftest every-legacy-pad-is-imported-or-skipped-with-a-reason
  (testing "every set-cue!, cue/code and cue/put of tolglow.page/effects, with cue/put's real pads"
    (is (= #{[0 0] [0 1] [0 2] [0 3] [0 4] [0 5] [0 6] [0 7]
             [1 0] [1 1] [1 2] [1 4] [1 5] [2 0] [3 1] [3 2] [3 3]
             [4 1] [4 2] [4 3] [4 4] [4 5]
             [5 0] [5 1] [5 4] [5 5] [5 6] [5 7]
             [6 0] [6 1] [6 2] [6 4] [6 7]
             [7 2] [7 3] [7 4] [7 5] [7 6]}
           (set (keys cells)))))
  (testing "code pads and strip-only pads are skipped with the reason"
    (is (= #{[1 0] [1 1] [1 2] [1 4] [1 5] [2 0] [3 1] [3 2] [3 3] [0 5] [0 6] [5 1] [6 1] [6 4]}
           (set (keep (fn [[at c]] (when (:skip c) at)) cells))))
    (is (every? #(re-find #"^Code cue: " (:skip (cells %))) [[1 0] [1 1] [1 2] [1 4] [1 5] [2 0] [3 1] [3 2] [3 3]]))
    (is (re-find #":show/end-all" (:skip (cells [3 2]))))
    (is (every? #(re-find #"no LED strips" (:skip (cells %))) [[0 5] [0 6] [5 1] [6 1] [6 4]])))
  (testing "the third confetti covers :bloom-link on [5 6], and every cue is published"
    (is (= :fx-confetti-3 (:cue-id (cells [5 6]))))
    (is (= :fx-confetti-3 (get-in @model [:pages :effects :cells [5 1]])) "Legacy [5 6], counted from the top")
    (doseq [{:keys [cue-id]} (vals cells) :when cue-id]
      (is (cue cue-id) (str cue-id)))))

(deftest cues-keep-their-legacy-priority-colour-and-held-pads
  (is (= {:fx-bloom-keyhole-held 1000 :fx-bloom-reverse 1002 :fx-bloom-mod 2001 :fx-bloom-stripe-2 1012
          :fx-bloom-keyhole 2001 :fx-bloom-moving-mini 20 :fx-sparkle-red 20 :fx-confetti-4 10
          :fx-pinstripe-3 0 :fx-stripe-pan 0}
         (into {} (for [id [:fx-bloom-keyhole-held :fx-bloom-reverse :fx-bloom-mod :fx-bloom-stripe-2
                            :fx-bloom-keyhole :fx-bloom-moving-mini :fx-sparkle-red :fx-confetti-4
                            :fx-pinstripe-3 :fx-stripe-pan]]
                    [id (:priority (cue id))]))))
  (is (= #{:fx-bloom-reverse}
         (set (keep (fn [{:keys [cue-id]}] (when (= :held (:launch-mode (cue cue-id))) cue-id)) (vals cells)))))
  (is (= "#ff4500" (:swatch (cue :fx-confetti-4))))
  (is (= ["#ff0000" "#ff0000" "#ff0000"] (map (comp :swatch cue) [:fx-confetti :fx-confetti-2 :fx-confetti-3]))))

(deftest every-cue-launches-and-changes-over-four-bars
  (doseq [{:keys [cue-id]} (vals cells) :when cue-id
          :let [effect-id (:effect-id (cue cue-id))
                ;; The legacy default chance (1e-4 per frame) suited hundreds of
                ;; strip pixels; the gig's 16 heads need a higher one to show.
                launch (if (re-find #"sparkle" (name cue-id)) {cue-id {:params {:chance 0.05}}} {})
                ids (if (filters effect-id) [:test-base cue-id] [cue-id])
                snapshots (run ids (range 0 8000 250) launch)
                views (map (fn [s] (into {} (for [id rig/all-fixtures]
                                              [id (select-keys (get-in s [:output :values id])
                                                               [:emitted-color :direction])])))
                           snapshots)]]
    (is (empty? (faults snapshots)) (str cue-id))
    (if (static effect-id)
      (is (= 1 (count (distinct views))) (str cue-id " holds still"))
      (is (< 1 (count (distinct views))) (str cue-id " changes over four bars")))))

(deftest a-bloom-band-sweeps-out-from-the-centre-on-the-beat
  ;; Minis: distances 4.24 (1 and 3), 3.0 (2) and 0.2 (4) from the X/Y origin;
  ;; the sine starts at :min 0 on the transport's beat 0 and reaches :max 1 at beat 2.
  (let [[start peak] (run [:fx-bloom-moving-mini] [0 (Math/round (* 2 beat-ms))])
        green (colors/rgb :green) dark [0.0 0.0 0.0]]
    (is (= [dark dark dark green] (map #(color start %) [:moving-mini-1 :moving-mini-2 :moving-mini-3 :moving-mini-4])))
    (is (= [green dark green dark] (map #(color peak %) [:moving-mini-1 :moving-mini-2 :moving-mini-3 :moving-mini-4])))
    (is (= (set (rig/resolve-name :moving-mini))
           (set (get-in @model [:registry :effects :fx-bloom-moving-mini :targets])))
        "The bloom only touches its own group")))

(deftest a-keyhole-bloom-darkens-only-its-halo
  ;; As tolglow.fx/bloom drew it: the window and everything past the halo keep
  ;; the lighting beneath; the halo darkens by at most 20%.
  (let [snapshots (run [:test-base :fx-bloom-keyhole] (range 0 8000 50))
        base [0.6 0.8 1.0]
        ratios (for [s snapshots id rig/all-fixtures] (/ (second (color s id)) 0.8))]
    (is (= base (color (first snapshots) :moving-2)) "Inside the window at beat 0")
    (is (= base (color (first snapshots) :wash-8)) "Past the halo at beat 0")
    (is (every? #(<= 0.799 % 1.0000001) ratios) "Never darker than 80% of the lighting beneath")
    (is (some #(< 0.8 % 0.99) ratios) "Heads crossing the halo darken part way")))

(deftest the-held-bloom-sits-at-min
  ;; param/auto-vm bound "held" to a missing level, 0, clamped to :min..:max.
  (let [[s] (run [:fx-bloom-held-halo] [100])
        purple (colors/rgb :purple)]
    (is (= purple (color s :moving-2)) "moving-2 sits 0.05 from the centre")
    (is (= [0.0 0.0 0.0] (color s :wash-1)) "wash-1 is the furthest head")))

(deftest a-black-bloom-darkens-the-lighting-beneath
  (let [[start peak] (run [:test-base :fx-bloom-black] [0 (Math/round (* 2 beat-ms))])]
    (is (= [0.0 0.0 0.0] (color start :moving-2)))
    (is (= [0.6 0.8 1.0] (color start :wash-8)))
    (is (= [0.0 0.0 0.0] (color peak :wash-8)))))

(defn- lit [snapshots]
  (mapv (fn [s] (mapv #(color s %) rig/all-fixtures)) snapshots))

(deftest a-sparkle-replays-from-its-seed
  (let [times (range 0 8000 50)
        sparks (fn [seed] (lit (run [:fx-sparkle-red] times {:fx-sparkle-red {:params {:chance 0.05 :seed seed}}})))
        a (sparks 7.0)]
    (is (< 10 (count (filter #(some (fn [c] (some pos? c)) %) a))) "Sparks appear")
    (is (= a (sparks 7.0)) "The same seed replays the same frames")
    (is (not= a (sparks 8.0)) "Another seed sparks elsewhere")
    (testing "a spark starts at the colour and fades out"
      (let [red (fn [frame] (map first frame))
            peaks (filter pos? (mapcat red a))]
        (is (< 0.6 (apply max peaks)) "Red, saturation capped then cut by 0.3")
        (is (< (apply min peaks) 0.2))))))

(deftest pinstripe-columns-alternate-colours-and-move-each-step
  ;; wash-1 (X -4.2) and wash-2 (X -3.0) are neighbouring columns; a step is 4 beats.
  (let [[a b] (run [:fx-pinstripe-2] [100 (Math/round (+ 100 (* 4 beat-ms)))])
        blue (colors/rgb :blue) red (colors/rgb :red)]
    (is (= #{blue red} (set [(color a :wash-1) (color a :wash-2)])))
    (is (= (color a :wash-1) (color a :wash-3)) "Every other column matches")
    (is (= [(color a :wash-2) (color a :wash-1)] [(color b :wash-1) (color b :wash-2)]) "The next step swaps them")))

(defn- launched-at
  "Directions 100 ms after launching `cue-id` at `launch-ms` into the transport."
  [cue-id launch-ms]
  (let [runtime (show/create-runtime {:model @model :workspace-options nil})]
    (try
      (show/tick! runtime launch-ms)
      (let [receipt (show/submit! runtime {:op :cue/launch :cue-id cue-id :source source})]
        (show/tick! runtime (+ launch-ms 1))
        (is (= :accepted (:status (deref receipt 1000 :no-answer))))
        (show/tick! runtime (+ launch-ms 100))
        (into {} (for [id rig/moving-heads]
                   [id (mapv #(/ (Math/round (* 1000.0 %)) 1000.0)
                             (get-in (show/snapshot runtime) [:output :values id :direction]))])))
      (finally (show/stop! runtime)))))

(deftest stripes-point-alternate-columns-at-tilt-10-and-45
  ;; :moving-mini-1 (X -3.0) and :moving-2 (X 0.2) fall in different stripes.
  ;; cue/stripe ignored the page's values, so both pads tilt 10 and 45.
  (let [at-zero (launched-at :fx-stripe-pan 0)
        tilt-down (fn [id] (- (get-in at-zero [id 1])))]
    (is (< 0.6 (tilt-down :moving-mini-1)) "Stripe 1 starts on the second value, tilt 45")
    (is (< 0.1 (tilt-down :moving-2) 0.25) "Stripe 0 on the first, tilt 10")
    (is (= (get at-zero :moving-2) (get at-zero :moving-mini-3)))
    (is (= at-zero (launched-at :fx-stripe-pan (Math/round (* 6 beat-ms))))
        "The pattern starts from launch, not from the transport")
    (is (= (launched-at :fx-stripe-tilt 0) at-zero) "Both stripe pads do the same")))

(deftest confetti-flakes-last-their-duration-plus-a-beat
  ;; Legacy kept a flake while now <= born + duration: one-beat flakes show for two.
  (let [snapshots (run [:fx-confetti] (range 0 12000 50) {:fx-confetti {:params {:min-dur 1.0 :max-dur 1.0}}})
        runs (for [id rig/all-fixtures
                   run (partition-by identity (map #(color % id) snapshots))
                   :when (some pos? (first run))]
               (count run))
        frames-per-beat (/ beat-ms 50.0)
        saturation (fn [c] (let [hi (apply max c) lo (apply min c)]
                             (if (zero? hi) 0.0 (/ (- hi lo) (- 1.0 (Math/abs (- (+ hi lo) 1.0)))))))]
    (is (< 10 (count runs)))
    (is (< (* 1.5 frames-per-beat) (apply max runs) (* 2.1 frames-per-beat)))
    (is (every? #(<= (saturation %) 0.7501)
                (filter #(some pos? %) (mapcat (fn [s] (map #(color s %) rig/all-fixtures)) snapshots)))
        "Saturation stays under color/create's 0.75 cap")))

(deftest sparkle-purple-turns-its-hue-by-radians
  ;; (color/h 0.30 :purple) rotated the hue by 0.30 rad, about 17 degrees.
  (let [purple (get-in @model [:registry :effects :fx-sparkle-purple :params :color :default])
        [r g b] purple
        hi (max r g b) d (- hi (min r g b))
        hue (* 60.0 (cond (= hi r) (mod (/ (- g b) d) 6.0) (= hi g) (+ 2.0 (/ (- b r) d)) :else (+ 4.0 (/ (- r g) d))))]
    (is (< 285.0 hue 305.0) (str "hue " hue))))

(def ^:private legacy-keys
  "Every keyed legacy pad: its Afterglow effect key and end keys (tolglow.cue/group-parts)."
  (merge (zipmap [:aim-fan :twirl] (repeat [:movement #{:move-moving}]))
         (zipmap [:can-can :can-can-2] (repeat [:move-all #{:movement}]))
         (zipmap [:can-can-direction :can-can-pan-tilt] (repeat [:movement nil]))
         {:circle-chain [:moving-circles nil] :crossover [:crossover nil] :moving-cross [:moving-dimmers nil]
          :fx-bloom-moving-mini [:moving-mini-bloom nil]
          :fx-bloom-mod [:bloom-tol nil] :fx-bloom-stripe-2 [:bloom-stripe-2 nil]
          :fx-bloom-keyhole [:bloom-keyhole nil] :fx-bloom-reverse [:bloom-reverse-tol nil]}
         (zipmap [:fx-bloom-black :fx-bloom-halo-mods :fx-bloom-held-halo :fx-bloom-keyhole-held
                  :fx-bloom-keyhole-mods :fx-bloom-random-halo] (repeat [:bloom nil]))
         (zipmap [:fx-confetti :fx-confetti-2 :fx-confetti-3 :fx-confetti-4] (repeat [:confetti nil]))
         (zipmap [:fx-pinstripe-2 :fx-pinstripe-3 :fx-pinstripe-4] (repeat [:pinstripe nil]))
         (zipmap [:fx-sparkle-blue :fx-sparkle-blue-2 :fx-sparkle-purple :fx-sparkle-red] (repeat [:sparkle nil]))
         (zipmap [:fx-stripe-pan :fx-stripe-tilt] (repeat [:stripe nil]))
         (zipmap [:sweep-random-moving-mini :sweep-saw-moving-mini :sweep-triangle-moving-mini]
                 (repeat [:moving-mini-sweep nil]))
         ;; Main dimmer pages: cue/strobe keyed <group>-strobe; cue/auto keyed every
         ;; oscillator row of a column by its group and the dimmer-effect function.
         (into {} (for [[group suffix] [[nil ""] [:moving ""] [:moving-mini ""] [:wash ""]
                                        [:moving-1 "-units"] [:moving-2 "-units"] [:moving-mini-1 "-units"]
                                        [:moving-mini-2 "-units"] [:moving-mini-3 "-units"]]
                        :let [g (if group (name group) "all")
                              k #(keyword (if group (str (name group) "-" %) %))]
                        [id k] (cons [(str "dimmer-strobe-" g suffix) (k "strobe")]
                                     (for [t ["held" "level" "random" "sawtooth" "triangle" "sine" "square"]]
                                       [(str "dimmer-" t "-" g suffix) (k "dimmer-effect")]))]
                    [(keyword id) [k nil]]))
         (into {} (for [suffix ["-2" "-units"]
                        t ["held" "level" "random" "sawtooth" "triangle" "sine" "square"]]
                    [(keyword (str "dimmer-" t "-all" suffix)) [:dimmer-effect nil]]))
         ;; Pointing pages: cue/pointing and cue/pointing-lfo both keyed <kind>-<head>.
         (into {} (for [kind ["aim" "dir" "pt" "pt-raw"]
                        head ["moving-1" "moving-2" "moving-mini-1" "moving-mini-2" "moving-mini-3" "moving-mini-4"]
                        id (cons (str kind "-lfo-" head)
                                 (for [row ["" "-a" "-a-flip" "-b" "-b-flip"]] (str kind "-" head row)))]
                    [(keyword id) [(keyword (str kind "-" head)) nil]]))
         ;; Group flip cues: cue/pointing-transform keyed <kind>-<group>-transform.
         (into {} (for [kind ["aim" "dir" "pt" "pt-raw"] group ["a" "b"] flip ["x" "xy"]]
                    [(keyword (str "pointing-flip-" kind "-" group "-" flip))
                     [(keyword (str kind "-" group "-transform")) nil]]))
         ;; Effects 2.
         (zipmap [:chase-test-1 :chase-test-2 :chase-test-3] (repeat [:chase nil]))
         (zipmap [:chase-color :chase-color-pad :chase-color-gap] (repeat [:color-chase nil]))
         (zipmap [:chase-shoot-orange :chase-shoot-blue-htp :chase-shoot-blue :chase-shoot-black
                  :chase-shoot-sparkle :chase-shoot-bloom] (repeat [:shoot nil]))
         {:chase-random [:chase-random nil] :chase-osc [:chase-osc nil] :chase-blanker-blacker [:chase-fade nil]}
         ;; Colour pages: cue/color keyed <group>-color.
         (into {} (for [[group suffix] [[nil ""] [:moving ""] [:moving-mini ""] [:wash ""]
                                        [:moving-1 "-units"] [:moving-2 "-units"] [:moving-mini-1 "-units"]
                                        [:moving-mini-2 "-units"] [:moving-mini-3 "-units"] [:moving-mini-4 "-units"]]
                        color ["royalblue" "purple" "orange" "red" "forestgreen" "pink" "white" "black"]]
                    [(keyword (str "color-" (if group (name group) "all") "-" color suffix))
                     [(keyword (if group (str (name group) "-color") "color")) nil]]))
         ;; Modulator page.
         {:modulator-saturation-saw [:transform-saturation-saw nil]
          :modulator-saturation-square [:transform-saturation-square nil]
          :modulator-hsl [:transform-hsl nil] :modulator-hue-sine [:transform-hue nil]}
         ;; Channel pages: cue/auto keyed every row by its channel and tolglow.fx/channel.
         (into {} (for [[page channel] [[:color :red] [:color :green] [:color :blue] [:color :white]
                                        [:global :pan] [:global :tilt] [:global :white] [:global :strobe]]
                        t ["held" "level" "random" "sawtooth" "triangle" "sine" "square"]]
                    [(keyword (str "channel-" (name page) "-" (name channel) "-" t))
                     [(keyword (str (name channel) "-channel")) nil]]))))

(defn- phases [snapshot] (into {} (map (juxt :cue-id :phase)) (:instances snapshot)))

(deftest legacy-keys-anchored-to-the-legacy-builders
  ;; Literal keys read off tolglow.cue: auto keys by group + printed fx fn, not
  ;; param (cue.clj group-parts in auto); pointing and pointing-lfo both key
  ;; <kind>-<head>; channel-control keys by channel; color by group.
  (is (= {:dimmer-sine-moving-mini-1-units :moving-mini-1-dimmer-effect
          :pt-raw-lfo-moving-mini-4 :pt-raw-moving-mini-4 :pt-raw-moving-mini-4-a :pt-raw-moving-mini-4
          :aim-moving-1-a-flip :aim-moving-1
          :channel-color-white-square :white-channel :channel-global-white-sine :white-channel
          :color-moving-red :moving-color :color-moving-black :moving-color :color-all-royalblue :color}
         (into {} (for [id [:dimmer-sine-moving-mini-1-units :pt-raw-lfo-moving-mini-4 :pt-raw-moving-mini-4-a
                            :aim-moving-1-a-flip :channel-color-white-square :channel-global-white-sine
                            :color-moving-red :color-moving-black :color-all-royalblue]]
                    [id (:effect-key (cue id))]))))
  (testing "a head's pointing LFO ends its aim pad"
    (let [phases (phases (first (run [:pt-raw-moving-mini-4-a :pt-raw-lfo-moving-mini-4] [100])))]
      (is (not= :running (phases :pt-raw-moving-mini-4-a)))
      (is (= :running (phases :pt-raw-lfo-moving-mini-4))))))

(deftest pads-sharing-a-legacy-effect-key-end-each-other
  (is (= legacy-keys
         (into {} (for [[id c] (:cues (:registry @model)) :when (or (:effect-key c) (:end-keys c))]
                    [id [(:effect-key c) (:end-keys c)]]))))
  (let [phases (phases (first (run [:fx-sparkle-red :fx-sparkle-purple :fx-confetti] [100])))]
    (is (not= :running (phases :fx-sparkle-red)) "the second sparkle ended the first")
    (is (= [:running :running] (map phases [:fx-sparkle-purple :fx-confetti]))))
  (testing "a can-can ends aim fan, but twirl does not end a can-can"
    (let [phases (phases (first (run [:aim-fan :can-can :twirl] [100])))]
      (is (not= :running (phases :aim-fan)))
      (is (= [:running :running] (map phases [:can-can :twirl])))))
  (testing "a dimmer column's rows share a key; another column keeps running"
    (let [phases (phases (first (run [:dimmer-sine-moving :dimmer-square-moving :dimmer-sine-wash] [100])))]
      (is (not= :running (phases :dimmer-sine-moving)))
      (is (= [:running :running] (map phases [:dimmer-square-moving :dimmer-sine-wash])))))
  (testing "both :white channel columns share a key"
    (let [phases (phases (first (run [:channel-color-white-sine :channel-global-white-level] [100])))]
      (is (not= :running (phases :channel-color-white-sine)))
      (is (= :running (phases :channel-global-white-level))))))
